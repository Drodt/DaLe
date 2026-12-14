use paste::paste;

use super::*;

pub trait BaseVisit<'ir> {
    fn visit_use_item(&mut self, p: &'ir UsePath<'ir>, k: &'ir UseKind);
}

impl<'ir, T> BaseVisit<'ir> for T
where
    T: Visit<'ir>,
{
    fn visit_use_item(&mut self, p: &'ir UsePath<'ir>, k: &'ir UseKind) {
        visit_use_item(self, p, k);
    }
}

macro_rules! create_visitor_traits {
    ($($name:ident : $ty:ty), *) => {
        /// Syntax tree traversal to walk a shared borrow of a [Term] syntax tree.
        pub trait Visit<'ir>: BaseVisit<'ir> {
            $(
                paste!{
                    fn [< visit_ $name >] (&mut self, x: &'ir $ty) {
                        [< visit_ $name >](self, x)
                    }
                }
            )*
        }

        $(
            impl<'ir> Visitable<'ir> for $ty {
                fn visit<V: Visit<'ir>>(&'ir self, v: &mut V) {
                    paste!{
                        v.[< visit_ $name >](self)
                    }
                }
            }
        )*
    };
}

/// Conveniance trait for traversal of a shared borrow of a syntax tree.
pub trait Visitable<'ir> {
    fn visit<V: Visit<'ir>>(&'ir self, v: &mut V);
}

create_visitor_traits! {
  def_id: DefId,
  file: File<'ir>,
  file_id: FileId,
  module_item: ModuleItem<'ir>,
  module: Module<'ir>,
  theory: Theory<'ir>,
  path: Path<'ir>,
  path_segment: PathSegment,
  id: IrId,
  ident: Ident,
  item: Item<'ir>,
  item_id: ItemId,
  item_kind: ItemKind<'ir>,
  use_path: UsePath<'ir>,
  operator_decl: OperatorDecl<'ir>,
  function_decl: FunctionDecl<'ir>,
  sort_decl: SortDecl<'ir>,
  predicate_decl: PredicateDecl<'ir>,
  sort_ref: SortRef<'ir>,
  generic_param: GenericParam,
  term: Term<'ir>,
  term_kind: TermKind<'ir>,
  rule: Rule<'ir>,
  schema_var_decl: SchemaVarDecl<'ir>,
  term_or_seq: TermOrSeq<'ir>,
  seq: Seq<'ir>,
  goal_specs: GoalSpecs<'ir>,
  goal_spec: GoalSpec<'ir>,
  rule_sets: [RuleSetRef<'ir>],
  rule_set_ref: RuleSetRef<'ir>,
  rule_set_decl: RuleSetDecl<'ir>,
  cost_item: CostItem<'ir>,
  cost_param: CostParam<'ir>,
  cost_ty: CostTy<'ir>,
  expr: Expr<'ir>,
  call_arg: CallArg<'ir>,
  binder: Binder<'ir>,
  for_loop: ForLoop<'ir>
}

pub fn visit_file<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a File) {
    v.visit_file_id(&x.id);
    for i in x.items {
        v.visit_module_item(i);
    }
}

pub fn visit_module_item<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a ModuleItem<'a>) {
    match x {
        ModuleItem::Theory(t) => v.visit_theory(t),
        ModuleItem::Module(m) => v.visit_module(m),
    }
}

pub fn visit_module<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a Module<'a>) {
    v.visit_def_id(&x.id);
    v.visit_ident(&x.name);
    for i in x.items {
        v.visit_module_item(i);
    }
}

pub fn visit_def_id<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a DefId) {
    v.visit_file_id(&x.file);
}

pub fn visit_file_id<'a, V: Visit<'a> + ?Sized>(_: &mut V, _: &'a FileId) {}

pub fn visit_theory<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a Theory) {
    v.visit_def_id(&x.id);
    v.visit_ident(&x.name);
    for i in x.items {
        v.visit_item_id(i);
    }
}

pub fn visit_path<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a Path) {
    for s in x.segments {
        v.visit_path_segment(s);
    }
}

pub fn visit_path_segment<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a PathSegment) {
    v.visit_id(&x.id);
    v.visit_ident(&x.ident);
}

pub fn visit_id<'a, V: Visit<'a> + ?Sized>(_: &mut V, _: &'a IrId) {}

pub fn visit_ident<'a, V: Visit<'a> + ?Sized>(_: &mut V, _: &'a Ident) {}

pub fn visit_item<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a Item) {
    v.visit_item_kind(&x.kind);
}

pub fn visit_item_id<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a ItemId) {
    v.visit_id(&x.id);
}

pub fn visit_item_kind<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a ItemKind) {
    match x {
        ItemKind::Use(path, use_kind) => v.visit_use_item(path, use_kind),
        ItemKind::Operators(operator_decls) => {
            for d in *operator_decls {
                v.visit_operator_decl(d);
            }
        }
        ItemKind::Sorts(sort_decls) => {
            for d in *sort_decls {
                v.visit_sort_decl(d);
            }
        }
        ItemKind::DataTypes(_) => todo!(),
        ItemKind::Functions(function_decls) => {
            for d in *function_decls {
                v.visit_function_decl(d);
            }
        }
        ItemKind::Predicates(predicate_decls) => {
            for d in *predicate_decls {
                v.visit_predicate_decl(d);
            }
        }
        ItemKind::Axioms() => todo!(),
        ItemKind::Rules(rules) => {
            for r in *rules {
                v.visit_rule(r);
            }
        }
        ItemKind::RuleSets(rule_set_decls) => {
            for d in *rule_set_decls {
                v.visit_rule_set_decl(d);
            }
        }
        ItemKind::Costs(cost_items) => {
            for c in *cost_items {
                v.visit_cost_item(c);
            }
        }
        ItemKind::TermOrder(decls) => {
            for d in *decls {
                for p in d.groups.iter().flat_map(|g| g.iter()) {
                    v.visit_path(p);
                }
            }
        }
        ItemKind::Triggers(decls) => {
            for d in *decls {
                for o in d.ops {
                    v.visit_path(&o.path);
                }
            }
        }
        ItemKind::Options(_) => {}
        ItemKind::Settings(ss) => {
            for x in *ss {
                v.visit_path(&x.option);
            }
        }
        ItemKind::Problem(seq) => v.visit_seq(seq),
    }
}

pub fn visit_use_item<'a, V: Visit<'a> + ?Sized>(v: &mut V, p: &'a UsePath<'a>, _: &'a UseKind) {
    v.visit_use_path(p);
}

pub fn visit_use_path<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a UsePath<'a>) {
    for s in x.segments {
        v.visit_path_segment(s);
    }
}

pub fn visit_operator_decl<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a OperatorDecl<'a>) {
    v.visit_def_id(&x.id);
    v.visit_ident(&x.name);
    for p in x.params {
        v.visit_generic_param(p);
    }
    if let Some(b) = &x.bind {
        v.visit_sort_ref(b.sort);
    }
    for s in x.arg_sort_refs {
        v.visit_sort_ref(s);
    }
    v.visit_sort_ref(x.sort_ref);
}

pub fn visit_function_decl<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a FunctionDecl<'a>) {
    v.visit_def_id(&x.id);
    v.visit_ident(&x.name);
    for p in x.params {
        v.visit_generic_param(p);
    }
    if let Some(b) = &x.bind {
        v.visit_sort_ref(b.sort);
    }
    for s in x.arg_sort_refs {
        v.visit_sort_ref(s);
    }
    v.visit_sort_ref(x.sort_ref);
}

pub fn visit_sort_decl<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a SortDecl<'a>) {
    v.visit_def_id(&x.id);
    v.visit_ident(&x.name);
    for p in x.params {
        v.visit_generic_param(p);
    }
    if let Some((_, e)) = x.extends {
        v.visit_sort_ref(e);
    }
}

pub fn visit_predicate_decl<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a PredicateDecl<'a>) {
    v.visit_def_id(&x.id);
    v.visit_ident(&x.name);
    for p in x.params {
        v.visit_generic_param(p);
    }
    if let Some(b) = &x.bind {
        v.visit_sort_ref(b.sort);
    }
    for s in x.arg_sort_refs {
        v.visit_sort_ref(s);
    }
}

pub fn visit_sort_ref<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a SortRef) {
    v.visit_id(&x.id);
    v.visit_path(x.path);
    for a in x.args {
        v.visit_sort_ref(a);
    }
}

pub fn visit_generic_param<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a GenericParam) {
    v.visit_def_id(&x.id);
    v.visit_ident(&x.name);
}

pub fn visit_term<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a Term<'a>) {
    v.visit_id(&x.id);
    v.visit_term_kind(&x.kind);
}

pub fn visit_term_kind<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a TermKind<'a>) {
    match x {
        TermKind::Path(path, generic_args) => {
            v.visit_path(path);
            for a in *generic_args {
                v.visit_sort_ref(a);
            }
        }
        TermKind::Call(path, generic_args, terms) => {
            v.visit_path(path);
            for a in *generic_args {
                v.visit_sort_ref(a);
            }
            for t in *terms {
                v.visit_term(t);
            }
        }
        TermKind::Num(_) => {}
    }
}

pub fn visit_rule<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a Rule<'a>) {
    v.visit_def_id(&x.id);
    v.visit_ident(&x.name);
    for p in x.sort_vars {
        v.visit_generic_param(&p.param);
    }
    for p in x.sort_vars {
        if let Some((_, e)) = p.extends {
            v.visit_sort_ref(e);
        }
    }
    for sv in x.schema_vars {
        v.visit_schema_var_decl(sv);
    }
    if let Some(a) = &x.assumes {
        v.visit_term_or_seq(&a.1);
    }
    if let Some(a) = &x.find {
        v.visit_term_or_seq(&a.1);
    }
    for c in x.var_conds {
        match c {
            VarCond::NotFreeIn { sv, .. } | VarCond::IsNumberLiteral { sv, .. } => v.visit_term(sv),
        }
    }
    v.visit_goal_specs(&x.goal_specs);
    if let Some(a) = &x.rule_sets {
        v.visit_rule_sets(a.1);
    }
    if let Some(i) = &x.display_name {
        v.visit_ident(i);
    }
}

pub fn visit_schema_var_decl<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a SchemaVarDecl<'a>) {
    v.visit_def_id(&x.id);
    v.visit_ident(&x.name);
    v.visit_sort_ref(x.sort);
}

pub fn visit_term_or_seq<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a TermOrSeq<'a>) {
    match x {
        TermOrSeq::Term(term) => v.visit_term(term),
        TermOrSeq::Seq(seq) => v.visit_seq(seq),
    }
}

pub fn visit_seq<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a Seq<'a>) {
    v.visit_id(&x.id);
    for t in x.ante {
        v.visit_term(t);
    }
    for t in x.succ {
        v.visit_term(t);
    }
}

pub fn visit_goal_specs<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a GoalSpecs<'a>) {
    match x {
        GoalSpecs::CloseGoal(ir_id, ..) => v.visit_id(ir_id),
        GoalSpecs::Specs(goal_specs, ..) => {
            for s in *goal_specs {
                v.visit_goal_spec(s);
            }
        }
    }
}

pub fn visit_goal_spec<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a GoalSpec<'a>) {
    v.visit_id(&x.id);
    if let Some(name) = &x.name {
        v.visit_ident(name);
    }
    if let Some(a) = &x.replace_with {
        v.visit_term_or_seq(a);
    }
    if let Some(a) = &x.add {
        v.visit_term_or_seq(a);
    }
}

pub fn visit_rule_sets<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a [RuleSetRef<'a>]) {
    for r in x {
        v.visit_rule_set_ref(r);
    }
}

pub fn visit_rule_set_ref<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a RuleSetRef<'a>) {
    v.visit_id(&x.id);
    v.visit_path(&x.path);
    for a in x.args {
        v.visit_expr(a);
    }
}

pub fn visit_rule_set_decl<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a RuleSetDecl<'a>) {
    v.visit_def_id(&x.id);
    v.visit_ident(&x.name);
    for p in x.params {
        v.visit_cost_param(p);
    }
    for g in x.guards {
        v.visit_path(g);
    }
    for c in x.computes {
        v.visit_expr(c.var);
        for l in c.loops {
            v.visit_for_loop(l);
        }
        if let Some(cond) = c.cond {
            v.visit_expr(cond);
        }
        v.visit_expr(c.value);
    }
    if let Some(inst) = &x.instantiate {
        v.visit_expr(inst.var);
        v.visit_expr(inst.generator);
        v.visit_expr(inst.cost);
    }
    v.visit_expr(x.body);
}

pub fn visit_cost_item<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a CostItem<'a>) {
    v.visit_def_id(&x.id);
    v.visit_ident(&x.name);
    match &x.kind {
        CostItemKind::Const { ty, value } => {
            v.visit_cost_ty(ty);
            v.visit_expr(value);
        }
        CostItemKind::Fn { params, ret, body } => {
            for p in *params {
                v.visit_cost_param(p);
            }
            v.visit_cost_ty(ret);
            v.visit_expr(body);
        }
    }
}

pub fn visit_cost_param<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a CostParam<'a>) {
    v.visit_def_id(&x.id);
    v.visit_ident(&x.name);
    v.visit_cost_ty(&x.ty);
}

pub fn visit_cost_ty<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a CostTy<'a>) {
    v.visit_id(&x.id);
    v.visit_ident(&x.name);
    if let Some(a) = x.arg {
        v.visit_sort_ref(a);
    }
}

pub fn visit_expr<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a Expr<'a>) {
    v.visit_id(&x.id);
    match &x.kind {
        ExprKind::Int(_) | ExprKind::Float(_) | ExprKind::Top => {}
        ExprKind::Path(p) => v.visit_path(p),
        ExprKind::Call(p, args) => {
            v.visit_path(p);
            for a in *args {
                v.visit_call_arg(a);
            }
        }
        ExprKind::Unary(_, e) => v.visit_expr(e),
        ExprKind::Binary(_, a, b) => {
            v.visit_expr(a);
            v.visit_expr(b);
        }
        ExprKind::If(c, a, b) => {
            v.visit_expr(c);
            v.visit_expr(a);
            v.visit_expr(b);
        }
        ExprKind::Let {
            def,
            name,
            value,
            body,
        } => {
            v.visit_def_id(def);
            v.visit_ident(name);
            v.visit_expr(value);
            v.visit_expr(body);
        }
    }
}

pub fn visit_call_arg<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a CallArg<'a>) {
    match x {
        CallArg::Expr(e) => v.visit_expr(e),
        CallArg::Binder(b) => v.visit_binder(b),
    }
}

pub fn visit_binder<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a Binder<'a>) {
    v.visit_def_id(&x.def);
    v.visit_ident(&x.var);
    v.visit_expr(x.generator);
    v.visit_expr(x.body);
}

pub fn visit_for_loop<'a, V: Visit<'a> + ?Sized>(v: &mut V, x: &'a ForLoop<'a>) {
    v.visit_def_id(&x.def);
    v.visit_ident(&x.var);
    v.visit_expr(x.generator);
}
