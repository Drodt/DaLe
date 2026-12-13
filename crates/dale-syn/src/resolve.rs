use std::{fmt::Display, ops};

use dale_util::hash::{FxMap, FxSet};

use dale_index::Idx;
use dale_util::symbol::Symbol;
use indexmap::IndexMap;

use crate::{
    cost::{self, Stage},
    ctx::Ctx,
    ir::{DefId, DefKind, LocalDefId, Res},
    raw_theory::{
        self as raw, File, Ident, NodeId, PathSegment, Span, UseTree, UseTreeKind, Visit,
        visit_binder, visit_cost_item, visit_cost_param, visit_expr, visit_file, visit_for_loop,
        visit_function_decl, visit_generic_param, visit_item, visit_item_kind, visit_module,
        visit_predicate_decl, visit_rule, visit_rule_set_decl, visit_schema_var_decl, visit_sort,
        visit_sort_decl, visit_term, visit_theory, visit_use_tree,
    },
};

/// Resolves the names of `file`. The file is read top to bottom: at every point only what is
/// declared or imported above is visible, also to paths. So a theory can only use (or name by a
/// path) theories above it, and a path into the current theory sees its declarations above.
pub fn resolve<'cx>(cx: Ctx<'cx>, file: &File) -> Resolver {
    let mut r = Resolver::new();
    collect_defs(&mut r, file);
    let root = r.def_id(file.id);
    let mut sb = ScopeBuilder::new(cx, &mut r);
    sb.walk_module(&file.items, root, &mut Vec::new());
    r
}

/// The names declared directly in a module (or the file root): theories and modules share one
/// namespace.
#[derive(Default)]
struct ModuleData {
    names: IndexMap<Symbol, Res>,
}

/// The names a theory declares itself (not the ones it imports), per namespace.
type Exports = PerNS<IndexMap<Symbol, Res>>;

/// The module tree as far as it has been read: the names every module declares, the names every
/// theory exports, and the modules enclosing every theory. It grows while the file is read top
/// to bottom, so lookups only see what is declared above.
#[derive(Default)]
struct Modules {
    modules: FxMap<DefId, ModuleData>,
    exports: FxMap<DefId, Exports>,
    /// The enclosing modules of each theory, outermost (the file) first.
    scopes: FxMap<DefId, Vec<DefId>>,
}

impl Modules {
    /// Resolves the path of a theory, as written in `from`: the first segment is looked up in the
    /// modules enclosing `from`, innermost first; every further segment in the module the
    /// previous one named. The segments are recorded as resolved.
    fn resolve_theory_path(
        &self,
        resolver: &mut Resolver,
        from: DefId,
        segs: &[PathSegment],
        span: Span,
    ) -> Option<DefId> {
        let scope = &self.scopes[&from];
        let mut cur: Option<Res> = None;
        for (i, seg) in segs.iter().enumerate() {
            let name = seg.ident.node;
            let found = if i == 0 {
                scope
                    .iter()
                    .rev()
                    .find_map(|m| self.modules[m].names.get(&name).copied())
            } else {
                match cur {
                    Some(Res::Def(DefKind::Module, m)) => {
                        self.modules[&m].names.get(&name).copied()
                    }
                    _ => {
                        let prev = segs[i - 1].ident;
                        resolver
                            .errors
                            .push(ResolveErr::ExpectedModule(prev.node, prev.span));
                        return None;
                    }
                }
            };
            let Some(res) = found else {
                resolver
                    .errors
                    .push(ResolveErr::NotFound(name, Namespace::TheoryNS, seg.span));
                return None;
            };
            resolver.resolved.insert(seg.id, res);
            cur = Some(res);
        }
        match cur {
            Some(Res::Def(DefKind::Theory, def)) => Some(def),
            _ => {
                let last = segs.last().expect("non-empty path").ident;
                resolver
                    .errors
                    .push(ResolveErr::ExpectedTheory(last.node, span));
                None
            }
        }
    }
}

#[derive(Debug, Clone)]
pub enum ResolveErr {
    DuplicateName(Symbol, Span),
    NotFound(Symbol, Namespace, Span),
    NoRes(Span),
    InvalidStage(Symbol, Span),
    /// A path in a `\\use` that should name a theory names something else.
    ExpectedTheory(Symbol, Span),
    /// A path segment followed by `::` that is not a module.
    ExpectedModule(Symbol, Span),
    /// The theory (named) uses itself.
    CyclicUse(Symbol, Span),
    /// (option, number of `\\default` values): an option needs exactly one default.
    OptionDefault(Symbol, usize, Span),
    /// (option, value): not one of the values of the option.
    UnknownOptionValue(Symbol, Symbol, Span),
    /// A `\\settings` entry that does not name an option.
    ExpectedOption(Symbol, Span),
    /// An option set twice in `\\settings`.
    DuplicateSetting(Symbol, Span),
}

impl ResolveErr {
    pub fn format<'cx>(&self, cx: Ctx<'cx>) -> String {
        match self {
            ResolveErr::DuplicateName(symbol, _) => {
                format!(
                    "Already an element named {} in namespace",
                    cx.interner.get(*symbol)
                )
            }
            ResolveErr::NotFound(sym, ns, ..) => {
                format!(
                    "Failed to resolve symbol {} in {} namespace",
                    cx.interner.get(*sym),
                    ns
                )
            }
            ResolveErr::NoRes(_) => "No resolution found".to_string(),
            ResolveErr::ExpectedTheory(sym, _) => {
                format!("{} is not a theory", cx.interner.get(*sym))
            }
            ResolveErr::ExpectedModule(sym, _) => {
                format!("{} is not a module", cx.interner.get(*sym))
            }
            ResolveErr::CyclicUse(sym, _) => {
                format!("Theory {} uses itself", cx.interner.get(*sym))
            }
            ResolveErr::OptionDefault(sym, n, _) => format!(
                "Option {} needs exactly one `\\default` value, found {n}",
                cx.interner.get(*sym)
            ),
            ResolveErr::UnknownOptionValue(opt, val, _) => format!(
                "{} is not a value of the option {}",
                cx.interner.get(*val),
                cx.interner.get(*opt)
            ),
            ResolveErr::ExpectedOption(sym, _) => {
                format!("{} is not an option", cx.interner.get(*sym))
            }
            ResolveErr::DuplicateSetting(sym, _) => {
                format!("Option {} is set twice", cx.interner.get(*sym))
            }
            ResolveErr::InvalidStage(sym, _) => {
                format!(
                    "Unknown stage {} (expected one of taclet, app, formula, sequent, history)",
                    cx.interner.get(*sym)
                )
            }
        }
    }

    pub fn span(&self) -> &Span {
        match self {
            ResolveErr::DuplicateName(_, span) => span,
            ResolveErr::NotFound(_, _, span) => span,
            ResolveErr::NoRes(span) => span,
            ResolveErr::InvalidStage(_, span) => span,
            ResolveErr::ExpectedTheory(_, span) => span,
            ResolveErr::ExpectedModule(_, span) => span,
            ResolveErr::CyclicUse(_, span) => span,
            ResolveErr::OptionDefault(_, _, span) => span,
            ResolveErr::UnknownOptionValue(_, _, span) => span,
            ResolveErr::ExpectedOption(_, span) => span,
            ResolveErr::DuplicateSetting(_, span) => span,
        }
    }
}

pub struct Scope<R = Res> {
    pub bindings: IndexMap<Symbol, R>,
    pub kind: ScopeKind,
}

impl<R> Scope<R> {
    pub fn new(kind: ScopeKind) -> Self {
        Self {
            bindings: IndexMap::default(),
            kind,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScopeKind {
    Use,
    Normal,
    File,
    Theory,
    PossiblyGenericDecl,
    Rule,
}

#[derive(Debug, Clone, Copy)]
pub enum Namespace {
    OpNS,
    TheoryNS,
    RuleNS,
    RuleSetNS,
    SortNS,
    /// Constants, functions, parameters and locals of the cost language.
    CostNS,
}

impl Display for Namespace {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let s = match self {
            Namespace::OpNS => "operator",
            Namespace::TheoryNS => "theory",
            Namespace::RuleNS => "rule",
            Namespace::RuleSetNS => "rule sets",
            Namespace::SortNS => "sort",
            Namespace::CostNS => "cost",
        };
        Display::fmt(s, f)
    }
}

#[derive(Debug, Clone, Copy)]
pub struct PerNS<T> {
    pub op_ns: T,
    pub theory_ns: T,
    pub rule_ns: T,
    pub rule_set_ns: T,
    pub sort_ns: T,
    pub cost_ns: T,
}

impl<T> ops::Index<Namespace> for PerNS<T> {
    type Output = T;

    fn index(&self, index: Namespace) -> &Self::Output {
        match index {
            Namespace::OpNS => &self.op_ns,
            Namespace::TheoryNS => &self.theory_ns,
            Namespace::RuleNS => &self.rule_ns,
            Namespace::RuleSetNS => &self.rule_set_ns,
            Namespace::SortNS => &self.sort_ns,
            Namespace::CostNS => &self.cost_ns,
        }
    }
}

impl<T> ops::IndexMut<Namespace> for PerNS<T> {
    fn index_mut(&mut self, index: Namespace) -> &mut Self::Output {
        match index {
            Namespace::OpNS => &mut self.op_ns,
            Namespace::TheoryNS => &mut self.theory_ns,
            Namespace::RuleNS => &mut self.rule_ns,
            Namespace::RuleSetNS => &mut self.rule_set_ns,
            Namespace::SortNS => &mut self.sort_ns,
            Namespace::CostNS => &mut self.cost_ns,
        }
    }
}

impl<T> PerNS<T> {
    pub fn map<U, F: FnMut(T) -> U>(self, mut f: F) -> PerNS<U> {
        PerNS {
            op_ns: f(self.op_ns),
            theory_ns: f(self.theory_ns),
            rule_ns: f(self.rule_ns),
            rule_set_ns: f(self.rule_set_ns),
            sort_ns: f(self.sort_ns),
            cost_ns: f(self.cost_ns),
        }
    }
}

impl<T> Default for PerNS<T>
where
    T: Default,
{
    fn default() -> Self {
        Self {
            op_ns: Default::default(),
            theory_ns: Default::default(),
            rule_ns: Default::default(),
            rule_set_ns: Default::default(),
            sort_ns: Default::default(),
            cost_ns: Default::default(),
        }
    }
}

impl<T> PerNS<Option<T>> {
    pub fn is_empty(&self) -> bool {
        self.op_ns.is_none()
            && self.theory_ns.is_none()
            && self.rule_ns.is_none()
            && self.rule_set_ns.is_none()
            && self.sort_ns.is_none()
            && self.cost_ns.is_none()
    }
}

pub struct Resolver {
    node_id_to_def_id: FxMap<NodeId, LocalDefId>,
    next_def_id: LocalDefId,
    resolved: FxMap<NodeId, Res>,
    import_res_map: FxMap<NodeId, PerNS<Option<Res>>>,
    /// The values of every option, with their names; see [`Resolver::option_values`].
    option_values: FxMap<DefId, (Symbol, IndexMap<Symbol, DefId>)>,
    pub errors: Vec<ResolveErr>,
}

impl Resolver {
    pub fn new() -> Self {
        Self {
            node_id_to_def_id: FxMap::default(),
            next_def_id: LocalDefId::new(0),
            resolved: Default::default(),
            import_res_map: Default::default(),
            option_values: Default::default(),
            errors: Vec::new(),
        }
    }

    pub fn get_res(&self, id: NodeId) -> Option<Res> {
        self.resolved.get(&id).copied()
    }

    pub fn get_import_res(&self, id: NodeId) -> PerNS<Option<Res>> {
        self.import_res_map[&id]
    }

    pub fn def_id(&self, id: NodeId) -> DefId {
        self.node_id_to_def_id[&id].to_def_id()
    }

    /// The definition a declaration node introduces, if it introduces one.
    pub fn try_def_id(&self, id: NodeId) -> Option<DefId> {
        self.node_id_to_def_id.get(&id).map(|d| d.to_def_id())
    }

    /// What a simple `\\use` leaf imports, per namespace (`id` as for [`Self::get_import_res`]).
    pub fn try_import_res(&self, id: NodeId) -> Option<PerNS<Option<Res>>> {
        self.import_res_map.get(&id).copied()
    }

    /// The value named `value` of the option `option`.
    fn option_value(&self, option: DefId, value: Symbol) -> Option<DefId> {
        self.option_values.get(&option)?.1.get(&value).copied()
    }

    fn option_name(&self, option: DefId) -> Symbol {
        self.option_values[&option].0
    }
}

fn collect_defs(resolver: &mut Resolver, file: &File) {
    let mut coll = DefCollector::new(resolver);
    coll.visit_file(file);
}

pub struct DefCollector<'a> {
    resolver: &'a mut Resolver,
    in_operator_mode: bool,
}

impl<'a> DefCollector<'a> {
    pub fn new(resolver: &'a mut Resolver) -> Self {
        Self {
            resolver,
            in_operator_mode: false,
        }
    }

    pub(crate) fn create_def(
        &mut self,
        node_id: NodeId,
        name: Option<Symbol>,
        def_kind: DefKind,
    ) -> LocalDefId {
        assert!(
            !self.resolver.node_id_to_def_id.contains_key(&node_id),
            "adding a def for node id {:?}, name {:?}, data {:?} but a previous def exists: {:?}",
            node_id,
            name,
            def_kind,
            self.resolver.node_id_to_def_id.get(&node_id)
        );

        let id = self.resolver.next_def_id;
        self.resolver.next_def_id.increment_by(1);
        self.resolver.node_id_to_def_id.insert(node_id, id);
        id
    }
}

impl<'a, 'ast> Visit<'ast> for DefCollector<'a> {
    fn visit_file(&mut self, x: &'ast crate::raw_theory::File) {
        self.create_def(x.id, None, DefKind::File);
        visit_file(self, x);
    }

    fn visit_module(&mut self, x: &'ast raw::Module) {
        self.create_def(x.id, Some(x.name.node), DefKind::Module);
        visit_module(self, x);
    }

    fn visit_theory(&mut self, x: &'ast crate::raw_theory::Theory) {
        self.create_def(x.id, Some(x.name.node), DefKind::Theory);
        visit_theory(self, x);
    }

    fn visit_item(&mut self, x: &'ast crate::raw_theory::Item) {
        if let crate::raw_theory::ItemKind::Use(_) = &x.kind {
            self.create_def(x.id, None, DefKind::Use);
        }
        if let raw::ItemKind::Operators(..) = &x.kind {
            self.in_operator_mode = true;
        }
        visit_item(self, x);
        self.in_operator_mode = false;
    }

    fn visit_use_tree(&mut self, x: &'ast crate::raw_theory::UseTree) {
        if let raw::UseTreeKind::Nested { items, .. } = &x.kind {
            for (_, id) in items {
                self.create_def(*id, None, DefKind::Use);
            }
        }
        visit_use_tree(self, x);
    }

    fn visit_function_decl(&mut self, x: &'ast raw::FunctionDecl) {
        self.create_def(
            x.id,
            Some(x.name.node),
            if self.in_operator_mode {
                DefKind::Operator
            } else {
                DefKind::Fn
            },
        );
        visit_function_decl(self, x);
    }

    fn visit_sort_decl(&mut self, x: &'ast raw::SortDecl) {
        self.create_def(x.id, Some(x.name.node), DefKind::Sort);
        visit_sort_decl(self, x);
    }

    fn visit_predicate_decl(&mut self, x: &'ast raw::PredicateDecl) {
        self.create_def(x.id, Some(x.name.node), DefKind::Pred);
        visit_predicate_decl(self, x);
    }

    fn visit_generic_param(&mut self, x: &'ast raw::GenericParam) {
        self.create_def(x.id, Some(x.name.node), DefKind::SortParam);
    }

    fn visit_rule(&mut self, x: &'ast raw::Rule) {
        self.create_def(x.id, Some(x.name.node), DefKind::Rule);
        visit_rule(self, x);
    }

    fn visit_schema_var_decl(&mut self, x: &'ast raw::SchemaVarDecl) {
        self.create_def(x.id, Some(x.name.node), DefKind::SchemaVar);
    }

    fn visit_rule_set_decl(&mut self, x: &'ast raw::RuleSetDecl) {
        self.create_def(x.id, Some(x.name.node), DefKind::RuleSet);
        visit_rule_set_decl(self, x);
    }

    fn visit_cost_item(&mut self, x: &'ast raw::CostItem) {
        let (name, kind) = match &x.kind {
            raw::CostItemKind::Const { name, .. } => (name.node, DefKind::CostConst),
            raw::CostItemKind::Fn { name, .. } => (name.node, DefKind::CostFn),
        };
        self.create_def(x.id, Some(name), kind);
        visit_cost_item(self, x);
    }

    fn visit_option_decl(&mut self, x: &'ast raw::OptionDecl) {
        let option = self
            .create_def(x.id, Some(x.name.node), DefKind::CostOption)
            .to_def_id();
        let mut values = IndexMap::default();
        for v in &x.values {
            let def = self.create_def(v.id, Some(v.name.node), DefKind::CostOptionValue);
            values.entry(v.name.node).or_insert(def.to_def_id());
        }
        self.resolver
            .option_values
            .insert(option, (x.name.node, values));
    }

    fn visit_cost_param(&mut self, x: &'ast raw::CostParam) {
        self.create_def(x.id, Some(x.name.node), DefKind::CostParam);
        visit_cost_param(self, x);
    }

    fn visit_expr(&mut self, x: &'ast raw::Expr) {
        if let raw::ExprKind::Let(id, name, ..) = &x.kind {
            self.create_def(*id, Some(name.node), DefKind::CostLocal);
        }
        visit_expr(self, x);
    }

    fn visit_binder(&mut self, x: &'ast raw::Binder) {
        self.create_def(x.id, Some(x.var.node), DefKind::CostLocal);
        visit_binder(self, x);
    }

    fn visit_for_loop(&mut self, x: &'ast raw::ForLoop) {
        self.create_def(x.id, Some(x.var.node), DefKind::CostLocal);
        visit_for_loop(self, x);
    }
}

pub struct ScopeBuilder<'a, 'cx> {
    cx: Ctx<'cx>,
    scopes: PerNS<Vec<Scope>>,
    resolver: &'a mut Resolver,
    in_operator_context: bool,
    expected_ns: Namespace,
    modules: Modules,
    /// The theory being resolved.
    theory: Option<DefId>,
    active_id: Option<NodeId>,
    /// The options set by the `\\settings` of the problem.
    settings: FxSet<DefId>,
}

impl<'a, 'cx> ScopeBuilder<'a, 'cx> {
    /// Resolves the loops of an `instantiate`, then `body` in the scope of all their variables.
    /// Each generator sees the variables of the loops before it.
    fn resolve_loops(&mut self, loops: &[raw::ForLoop], body: &dyn Fn(&mut Self)) {
        let [l, rest @ ..] = loops else {
            return body(self);
        };
        self.visit_expr(&l.generator);
        let def = self.resolver.node_id_to_def_id[&l.id].to_def_id();
        self.with_scope(Namespace::CostNS, ScopeKind::Normal, |this| {
            this.add_res(Namespace::CostNS, l.var, Res::Def(DefKind::CostLocal, def));
            this.resolve_loops(rest, body);
        });
    }

    pub fn new(cx: Ctx<'cx>, resolver: &'a mut Resolver) -> Self {
        Self {
            cx,
            scopes: PerNS::default(),
            resolver,
            in_operator_context: false,
            expected_ns: Namespace::TheoryNS,
            modules: Modules::default(),
            theory: None,
            active_id: None,
            settings: FxSet::default(),
        }
    }

    fn with_scope<T>(
        &mut self,
        ns: Namespace,
        kind: ScopeKind,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        self.scopes[ns].push(Scope::new(kind));
        let r = f(self);
        self.scopes[ns].pop();
        r
    }

    fn with_generics<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        self.scopes[Namespace::SortNS].push(Scope::new(ScopeKind::PossiblyGenericDecl));
        self.scopes[Namespace::OpNS].push(Scope::new(ScopeKind::PossiblyGenericDecl));
        let r = f(self);
        self.scopes[Namespace::OpNS].pop();
        self.scopes[Namespace::SortNS].pop();
        r
    }

    fn add_res(&mut self, ns: Namespace, ident: Ident, res: Res) {
        let Some(scope) = self.scopes[ns].last_mut() else {
            panic!("Encountered non-existent scope while adding {res:?}")
        };
        match scope.bindings.entry(ident.node) {
            indexmap::map::Entry::Occupied(_) => {
                self.resolver
                    .errors
                    .push(ResolveErr::DuplicateName(ident.node, ident.span));
            }
            indexmap::map::Entry::Vacant(v) => {
                v.insert(res);
            }
        };
        // Declarations of the theory itself (never locals, parameters or schema variables) can
        // be named by paths from here on.
        if let Res::Def(
            DefKind::Operator
            | DefKind::Fn
            | DefKind::Pred
            | DefKind::Sort
            | DefKind::Rule
            | DefKind::RuleSet
            | DefKind::CostConst
            | DefKind::CostFn
            | DefKind::CostOption,
            _,
        ) = res
            && let Some(theory) = self.theory
        {
            self.modules.exports.entry(theory).or_default()[ns]
                .entry(ident.node)
                .or_insert(res);
        }
    }

    fn declare(&mut self, module: DefId, name: Ident, res: Res) {
        let data = self.modules.modules.entry(module).or_default();
        match data.names.entry(name.node) {
            indexmap::map::Entry::Occupied(_) => {
                self.resolver
                    .errors
                    .push(ResolveErr::DuplicateName(name.node, name.span));
            }
            indexmap::map::Entry::Vacant(v) => {
                v.insert(res);
            }
        }
    }

    /// Reads the items of a module (or the file) in order. A theory or module is declared before
    /// its contents are read, so paths inside it can name it.
    fn walk_module(&mut self, items: &[raw::ModuleItem], module: DefId, scope: &mut Vec<DefId>) {
        self.modules.modules.entry(module).or_default();
        scope.push(module);
        for item in items {
            match item {
                raw::ModuleItem::Theory(t) => {
                    let def = self.resolver.def_id(t.id);
                    self.declare(module, t.name, Res::Def(DefKind::Theory, def));
                    self.modules.scopes.insert(def, scope.clone());
                    self.modules.exports.insert(def, Exports::default());
                    self.visit_theory(t);
                }
                raw::ModuleItem::Module(m) => {
                    let def = self.resolver.def_id(m.id);
                    self.declare(module, m.name, Res::Def(DefKind::Module, def));
                    self.walk_module(&m.items, def, scope);
                }
            }
        }
        scope.pop();
    }

    /// Resolves a path in a cost expression.
    ///
    /// Lookup order, first hit wins:
    /// 1. locals, parameters, constants and functions (`CostNS`);
    /// 2. for a callee: builtins, then operators; otherwise operators (and schema variables of
    ///    the enclosing rule), then builtins. So `has_op(t, all)` finds the operator `all`,
    ///    while `all(x in ...: ...)` is the builtin.
    fn resolve_expr_path(&mut self, id: NodeId, path: &raw::Path, is_callee: bool) {
        let last = path.segments.last().expect("non-empty path");
        let res = self.lookup_expr_path(path, is_callee);
        self.resolver.resolved.insert(last.id, res);
        self.resolver.resolved.insert(id, res);
    }

    fn lookup_expr_path(&mut self, path: &raw::Path, is_callee: bool) -> Res {
        let interner = self.cx.interner;
        if path.segments.len() != 1 {
            // `T::name`: a constant or function, else an operator, of the theory `T`.
            return self.resolve_qualified(path, &[Namespace::CostNS, Namespace::OpNS]);
        }
        let name = path.segments[0].ident.node;
        let lookup = |scopes: &Vec<Scope>| {
            scopes
                .iter()
                .rev()
                .find_map(|sc| sc.bindings.get(&name).copied())
        };
        if let Some(res) = lookup(&self.scopes[Namespace::CostNS]) {
            return res;
        }
        let is_builtin = cost::builtin(interner.get(name)).is_some();
        if is_callee && is_builtin {
            return Res::Builtin(name);
        }
        if let Some(res) = lookup(&self.scopes[Namespace::OpNS]) {
            return res;
        }
        if is_builtin {
            return Res::Builtin(name);
        }
        self.resolver
            .errors
            .push(ResolveErr::NotFound(name, Namespace::CostNS, path.span));
        Res::Err
    }

    /// Resolves a path `M1::...::T::name` with at least two segments: the prefix names a theory,
    /// looked up as in a `\\use`; `name` one of the theory's own declarations, in the first of
    /// `nss` that has it. Records the resolution of every segment.
    fn resolve_qualified(&mut self, path: &raw::Path, nss: &[Namespace]) -> Res {
        let (last, prefix) = path.segments.split_last().expect("non-empty path");
        let from = self.theory.expect("paths are resolved inside a theory");
        let prefix_span = Span(prefix[0].span.0, prefix[prefix.len() - 1].span.1);
        let res = match self
            .modules
            .resolve_theory_path(self.resolver, from, prefix, prefix_span)
        {
            None => Res::Err,
            Some(t) => {
                let exports = &self.modules.exports[&t];
                match nss
                    .iter()
                    .find_map(|ns| exports[*ns].get(&last.ident.node).copied())
                {
                    Some(res) => res,
                    None => {
                        self.resolver.errors.push(ResolveErr::NotFound(
                            last.ident.node,
                            nss[0],
                            last.span,
                        ));
                        Res::Err
                    }
                }
            }
        };
        self.resolver.resolved.insert(last.id, res);
        res
    }

    /// The option an expression names, if it is a path to one.
    fn option_of(&self, e: &raw::Expr) -> Option<DefId> {
        match (&e.kind, self.resolver.resolved.get(&e.id)) {
            (raw::ExprKind::Path(_), Some(Res::Def(DefKind::CostOption, opt))) => Some(*opt),
            _ => None,
        }
    }

    /// The value `value` of the option `opt`, reporting an error if it has none of that name.
    fn option_value_res(&mut self, opt: DefId, value: Ident) -> Res {
        match self.resolver.option_value(opt, value.node) {
            Some(v) => Res::Def(DefKind::CostOptionValue, v),
            None => {
                let name = self.resolver.option_name(opt);
                self.resolver
                    .errors
                    .push(ResolveErr::UnknownOptionValue(name, value.node, value.span));
                Res::Err
            }
        }
    }

    /// Brings the names of the theory a `\\use` leaf names into the current scopes.
    fn add_import_leaf(
        tree: &UseTree,
        td: &Exports,
        id: NodeId,
        scopes: &mut PerNS<Vec<Scope>>,
        import_res_map: &mut FxMap<NodeId, PerNS<Option<Res>>>,
    ) {
        let nss = [
            Namespace::OpNS,
            Namespace::RuleNS,
            Namespace::RuleSetNS,
            Namespace::SortNS,
            Namespace::CostNS,
        ];
        match &tree.kind {
            UseTreeKind::Simple(rename) => {
                let item = tree
                    .prefix
                    .segments
                    .last()
                    .expect("non-empty path")
                    .ident
                    .node;
                let mut import_res = PerNS::default();
                for ns in nss {
                    if let Some(r) = td[ns].get(&item) {
                        let s = scopes[ns].last_mut().unwrap();
                        let name = rename.map_or(item, |i| i.node);
                        s.bindings.insert(name, *r);
                        import_res[ns] = Some(*r);
                    }
                }
                import_res_map.insert(id, import_res);
            }
            UseTreeKind::Glob => {
                for ns in nss {
                    let s = scopes[ns].last_mut().unwrap();
                    s.bindings.extend(td[ns].iter());
                }
            }
            UseTreeKind::Nested { .. } => unreachable!("only leaves import"),
        }
    }

    /// Imports a `\\use` tree; `prefix` is the path of the enclosing nested trees.
    fn import_tree(&mut self, tree: &UseTree, id: NodeId, prefix: &[PathSegment]) {
        let mut path = prefix.to_vec();
        path.extend(tree.prefix.segments.iter().cloned());
        let theory_path = match &tree.kind {
            UseTreeKind::Nested { items, .. } => {
                for (t, nid) in items {
                    self.import_tree(t, *nid, &path);
                }
                return;
            }
            UseTreeKind::Glob => &path[..],
            UseTreeKind::Simple(_) => &path[..path.len() - 1],
        };
        let from = self.theory.expect("`\\use` inside a theory");
        let target = if theory_path.is_empty() {
            // `\\use Name;` has no theory to import from.
            let name = path.last().expect("non-empty path").ident;
            self.resolver
                .errors
                .push(ResolveErr::ExpectedTheory(name.node, name.span));
            None
        } else {
            self.modules
                .resolve_theory_path(self.resolver, from, theory_path, tree.span)
        };
        let Some(def) = target else {
            return;
        };
        if def == from {
            let name = path[theory_path.len() - 1].ident.node;
            self.resolver
                .errors
                .push(ResolveErr::CyclicUse(name, tree.span));
            return;
        }
        Self::add_import_leaf(
            tree,
            &self.modules.exports[&def],
            id,
            &mut self.scopes,
            &mut self.resolver.import_res_map,
        );
    }
}

impl<'a, 'ast, 'cx> Visit<'ast> for ScopeBuilder<'a, 'cx> {
    fn visit_theory(&mut self, x: &'ast crate::raw_theory::Theory) {
        self.theory = Some(self.resolver.def_id(x.id));
        let nss = [
            Namespace::OpNS,
            Namespace::RuleSetNS,
            Namespace::RuleNS,
            Namespace::SortNS,
            Namespace::CostNS,
        ];
        for ns in nss {
            self.scopes[ns].push(Scope::new(ScopeKind::Theory));
        }
        visit_theory(self, x);
        for ns in nss {
            while let Some(scope) = self.scopes[ns].pop() {
                if scope.kind == ScopeKind::File {
                    self.scopes[ns].push(scope);
                    break;
                }
            }
        }
        self.theory = None;
    }

    fn visit_item(&mut self, x: &'ast raw::Item) {
        self.active_id = Some(x.id);
        visit_item(self, x);
    }

    fn visit_item_kind(&mut self, x: &'ast raw::ItemKind) {
        if let raw::ItemKind::Operators(..) = &x {
            self.in_operator_context = true;
        } else if let raw::ItemKind::Use(..) = &x {
            let nss = [
                Namespace::OpNS,
                Namespace::RuleNS,
                Namespace::RuleSetNS,
                Namespace::SortNS,
                Namespace::CostNS,
            ];

            for ns in nss {
                self.scopes[ns].push(Scope::new(ScopeKind::Use));
            }

            visit_item_kind(self, x);

            for ns in nss {
                self.scopes[ns].push(Scope::new(ScopeKind::Normal));
            }
            return;
        }
        visit_item_kind(self, x);
        self.in_operator_context = false;
    }

    fn visit_use_tree(&mut self, x: &'ast raw::UseTree) {
        let id = self.active_id.take().expect("use tree of an item");
        self.import_tree(x, id, &[]);
    }

    fn visit_function_decl(&mut self, x: &'ast raw::FunctionDecl) {
        self.with_generics(|this| visit_function_decl(this, x));
        self.add_res(
            Namespace::OpNS,
            x.name,
            Res::Def(
                if self.in_operator_context {
                    DefKind::Operator
                } else {
                    DefKind::Fn
                },
                self.resolver.node_id_to_def_id[&x.id].to_def_id(),
            ),
        );
    }

    fn visit_sort_decl(&mut self, x: &'ast raw::SortDecl) {
        self.with_generics(|this| visit_sort_decl(this, x));
        self.add_res(
            Namespace::SortNS,
            x.name,
            Res::Def(
                DefKind::Sort,
                self.resolver.node_id_to_def_id[&x.id].to_def_id(),
            ),
        );
    }

    fn visit_rule_set_decl(&mut self, x: &'ast raw::RuleSetDecl) {
        if let Some(st) = &x.stage
            && Stage::parse(self.cx.interner.get(st.node)).is_none()
        {
            self.resolver
                .errors
                .push(ResolveErr::InvalidStage(st.node, st.span));
        }

        // Parameters, guards and body live in their own scope.
        self.with_scope(Namespace::CostNS, ScopeKind::Normal, |this| {
            for p in &x.params {
                this.visit_cost_param(p);
            }
            for g in &x.guards {
                this.visit_guard(g);
            }
            for c in &x.computes {
                this.visit_expr(&c.var);
                this.resolve_loops(&c.loops, &|this| {
                    if let Some(cond) = &c.cond {
                        this.visit_expr(cond);
                    }
                    this.visit_expr(&c.value);
                });
            }
            if let Some(i) = &x.instantiate {
                this.visit_expr(&i.var);
                this.visit_expr(&i.generator);
                this.visit_expr(&i.cost);
            }
            this.visit_expr(&x.body);
        });

        let def = self.resolver.node_id_to_def_id[&x.id].to_def_id();
        match x.ext {
            None => self.add_res(
                Namespace::RuleSetNS,
                x.name,
                Res::Def(DefKind::RuleSet, def),
            ),
            Some(_) => {
                // `extend` / `override` name a ruleset in scope, or one of another theory by a
                // path.
                let base = x.base.as_ref().expect("`extend` names its base");
                let old_ns = self.expected_ns;
                self.expected_ns = Namespace::RuleSetNS;
                self.visit_path(base);
                self.expected_ns = old_ns;
                let res = self.resolver.resolved[&base.segments.last().unwrap().id];
                self.resolver.resolved.insert(x.id, res);
            }
        }
    }

    fn visit_term_order_decl(&mut self, x: &'ast raw::TermOrderDecl) {
        let old_ns = self.expected_ns;
        self.expected_ns = match x.kind {
            raw::TermOrderKind::Literal => Namespace::OpNS,
            raw::TermOrderKind::Sort => Namespace::SortNS,
        };
        for p in x.groups.iter().flatten() {
            self.visit_path(p);
        }
        self.expected_ns = old_ns;
    }

    fn visit_trigger_decl(&mut self, x: &'ast raw::TriggerDecl) {
        let old_ns = self.expected_ns;
        self.expected_ns = Namespace::OpNS;
        for o in &x.ops {
            self.visit_path(&o.path);
        }
        self.expected_ns = old_ns;
    }

    fn visit_guard(&mut self, x: &'ast raw::Guard) {
        let seg = x.path.segments.last().expect("non-empty path");
        let res =
            if x.path.segments.len() == 1 && cost::is_guard(self.cx.interner.get(seg.ident.node)) {
                Res::Builtin(seg.ident.node)
            } else {
                self.resolver.errors.push(ResolveErr::NotFound(
                    seg.ident.node,
                    Namespace::CostNS,
                    x.path.span,
                ));
                Res::Err
            };
        self.resolver.resolved.insert(seg.id, res);
        self.resolver.resolved.insert(x.id, res);
    }

    fn visit_option_decl(&mut self, x: &'ast raw::OptionDecl) {
        let def = self.resolver.def_id(x.id);
        let defaults = x.values.iter().filter(|v| v.default).count();
        if defaults != 1 {
            self.resolver
                .errors
                .push(ResolveErr::OptionDefault(x.name.node, defaults, x.span));
        }
        let mut seen = FxSet::default();
        for v in &x.values {
            if !seen.insert(v.name.node) {
                self.resolver
                    .errors
                    .push(ResolveErr::DuplicateName(v.name.node, v.name.span));
            }
        }
        self.add_res(
            Namespace::CostNS,
            x.name,
            Res::Def(DefKind::CostOption, def),
        );
    }

    fn visit_setting(&mut self, x: &'ast raw::Setting) {
        let old_ns = self.expected_ns;
        self.expected_ns = Namespace::CostNS;
        self.visit_path(&x.option);
        self.expected_ns = old_ns;
        let last = x.option.segments.last().expect("non-empty path");
        let res = match self.resolver.resolved[&last.id] {
            Res::Def(DefKind::CostOption, opt) => {
                if !self.settings.insert(opt) {
                    self.resolver
                        .errors
                        .push(ResolveErr::DuplicateSetting(last.ident.node, x.span));
                }
                self.option_value_res(opt, x.value)
            }
            Res::Err => Res::Err,
            _ => {
                self.resolver
                    .errors
                    .push(ResolveErr::ExpectedOption(last.ident.node, x.option.span));
                Res::Err
            }
        };
        self.resolver.resolved.insert(x.id, res);
    }

    fn visit_cost_item(&mut self, x: &'ast raw::CostItem) {
        let def = self.resolver.node_id_to_def_id[&x.id].to_def_id();
        match &x.kind {
            raw::CostItemKind::Const { name, ty, value } => {
                self.visit_cost_ty(ty);
                self.visit_expr(value);
                self.add_res(Namespace::CostNS, *name, Res::Def(DefKind::CostConst, def));
            }
            raw::CostItemKind::Fn {
                name,
                params,
                ret,
                body,
            } => {
                // The function is added after its body: no recursion.
                self.with_scope(Namespace::CostNS, ScopeKind::Normal, |this| {
                    for p in params {
                        this.visit_cost_param(p);
                    }
                    this.visit_cost_ty(ret);
                    this.visit_expr(body);
                });
                self.add_res(Namespace::CostNS, *name, Res::Def(DefKind::CostFn, def));
            }
        }
    }

    fn visit_cost_param(&mut self, x: &'ast raw::CostParam) {
        self.visit_cost_ty(&x.ty);
        let def = self.resolver.node_id_to_def_id[&x.id].to_def_id();
        self.add_res(Namespace::CostNS, x.name, Res::Def(DefKind::CostParam, def));
    }

    fn visit_expr(&mut self, x: &'ast raw::Expr) {
        match &x.kind {
            raw::ExprKind::Int(_) | raw::ExprKind::Float(_) | raw::ExprKind::Top => {}
            raw::ExprKind::Path(p) => self.resolve_expr_path(x.id, p, false),
            raw::ExprKind::Call(p, args) => {
                self.resolve_expr_path(x.id, p, true);
                for a in args {
                    self.visit_call_arg(a);
                }
            }
            raw::ExprKind::Unary(_, e) => self.visit_expr(e),
            raw::ExprKind::Binary(op, a, b) => {
                self.visit_expr(a);
                // `option == value`: the value is a name of the option
                if let (raw::BinOp::Eq | raw::BinOp::Ne, Some(opt), raw::ExprKind::Path(p)) =
                    (op, self.option_of(a), &b.kind)
                    && let [seg] = &p.segments[..]
                {
                    let res = self.option_value_res(opt, seg.ident);
                    self.resolver.resolved.insert(seg.id, res);
                    self.resolver.resolved.insert(b.id, res);
                } else {
                    self.visit_expr(b);
                }
            }
            raw::ExprKind::If(c, a, b) => {
                self.visit_expr(c);
                self.visit_expr(a);
                self.visit_expr(b);
            }
            raw::ExprKind::Let(id, name, value, body) => {
                self.visit_expr(value);
                let def = self.resolver.node_id_to_def_id[id].to_def_id();
                self.with_scope(Namespace::CostNS, ScopeKind::Normal, |this| {
                    this.add_res(Namespace::CostNS, *name, Res::Def(DefKind::CostLocal, def));
                    this.visit_expr(body);
                });
            }
        }
    }

    fn visit_binder(&mut self, x: &'ast raw::Binder) {
        // The generator does not see the bound variable.
        self.visit_expr(&x.generator);
        let def = self.resolver.node_id_to_def_id[&x.id].to_def_id();
        self.with_scope(Namespace::CostNS, ScopeKind::Normal, |this| {
            this.add_res(Namespace::CostNS, x.var, Res::Def(DefKind::CostLocal, def));
            this.visit_expr(&x.body);
        });
    }

    fn visit_predicate_decl(&mut self, x: &'ast raw::PredicateDecl) {
        self.with_generics(|this| visit_predicate_decl(this, x));
        self.add_res(
            Namespace::OpNS,
            x.name,
            Res::Def(
                DefKind::Pred,
                self.resolver.node_id_to_def_id[&x.id].to_def_id(),
            ),
        );
    }

    fn visit_rule(&mut self, x: &'ast raw::Rule) {
        // schema variables (op namespace) and `\sortVar`s (sort namespace) are rule-local
        self.with_scope(Namespace::OpNS, ScopeKind::Rule, |this| {
            this.with_scope(Namespace::SortNS, ScopeKind::Rule, |this| {
                visit_rule(this, x);
            });
        });
        self.add_res(
            Namespace::RuleNS,
            x.name,
            Res::Def(
                DefKind::Rule,
                self.resolver.node_id_to_def_id[&x.id].to_def_id(),
            ),
        );
    }

    fn visit_schema_var_decl(&mut self, x: &'ast raw::SchemaVarDecl) {
        visit_schema_var_decl(self, x);
        self.add_res(
            Namespace::OpNS,
            x.name,
            Res::Def(
                DefKind::SchemaVar,
                self.resolver.node_id_to_def_id[&x.id].to_def_id(),
            ),
        );
    }

    fn visit_term(&mut self, x: &'ast raw::Term) {
        let old_ns = self.expected_ns;
        self.expected_ns = Namespace::OpNS;
        visit_term(self, x);
        let path = match &x.kind {
            raw::TermKind::Path(p) => p,
            raw::TermKind::Call(p, ..) => p,
            raw::TermKind::ParametricPath(path, ..) => path,
            raw::TermKind::ParametricCall(path, ..) => path,
            raw::TermKind::Num(_) => {
                self.expected_ns = old_ns;
                return;
            }
        };
        let last_seg_id = path.segments.last().unwrap().id;
        let res = self.resolver.resolved[&last_seg_id];
        self.resolver.resolved.insert(x.id, res);
        self.expected_ns = old_ns;
    }

    fn visit_sort(&mut self, x: &'ast raw::Sort) {
        let old_ns = self.expected_ns;
        self.expected_ns = Namespace::SortNS;
        visit_sort(self, x);
        self.expected_ns = old_ns;

        let path = match &x.kind {
            raw::SortKind::Simple(path) => path,
            raw::SortKind::Parametric(path, ..) => path,
        };
        self.resolver.resolved.insert(
            x.id,
            self.resolver.resolved[&path.segments.last().unwrap().id],
        );
    }

    fn visit_generic_param(&mut self, x: &'ast raw::GenericParam) {
        visit_generic_param(self, x);
        self.add_res(
            Namespace::SortNS,
            x.name,
            Res::Def(
                DefKind::SortParam,
                self.resolver.node_id_to_def_id[&x.id].to_def_id(),
            ),
        );
    }

    fn visit_rule_set_ref(&mut self, x: &'ast raw::RuleSetRef) {
        let old_ns = self.expected_ns;
        self.expected_ns = Namespace::RuleSetNS;
        self.visit_path(&x.path);
        self.expected_ns = old_ns;
        let res = self.resolver.resolved[&x.path.segments.last().unwrap().id];
        self.resolver.resolved.insert(x.id, res);
        // The arguments are evaluated in the scope of the rule (schema variables, `find`, ...).
        for a in &x.args {
            self.visit_expr(a);
        }
    }

    fn visit_path(&mut self, x: &'ast raw::Path) {
        if x.segments.len() > 1 {
            // Rules are never named by a path, so `expected_ns` is never `RuleNS` here.
            self.resolve_qualified(x, &[self.expected_ns]);
            return;
        }
        let seg = &x.segments[0];
        for sc in self.scopes[self.expected_ns].iter().rev() {
            if let Some(res) = sc.bindings.get(&seg.ident.node) {
                self.resolver.resolved.insert(seg.id, *res);
                return;
            }
        }

        self.resolver.errors.push(ResolveErr::NotFound(
            x.segments[0].ident.node,
            self.expected_ns,
            x.span,
        ));
        self.resolver.resolved.insert(seg.id, Res::Err);
    }
}
