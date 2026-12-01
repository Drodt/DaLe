use std::iter;

use dale_util::hash::FxMap;

use dale_util::{
    arena::DroplessArena,
    symbol::{Interner, Symbol},
};

mod costs;

use crate::{
    cost::{Stage, Ty},
    ir::{
        self, CostItem, Def, DefId, DefKind, FunctionDecl, GenericArg, GenericParam,
        GenericParamKind, IrId, ItemKind, Map, OperatorDecl, PredicateDecl, Res, RuleSetDecl,
        RuleSetRef, SchemaVarDecl, SortDecl, SortModifiers, SortRef, Term, TermKind,
        visit::{
            Visit, visit_function_decl, visit_operator_decl, visit_predicate_decl, visit_sort_decl,
            visit_term,
        },
    },
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Sort<'ir> {
    pub def_id: DefId,
    pub modifiers: SortModifiers,
    pub args: &'ir [GenArg<'ir>],
    pub extends: Option<&'ir Sort<'ir>>,
    /// A sort this checker cannot determine: a generic parameter whose argument was omitted (it
    /// is inferred when the term is built), or the sort of a number literal. It is compatible
    /// with every sort; `dale-logic` checks such terms exactly when it builds them.
    pub unknown: bool,
}

impl<'ir> Sort<'ir> {
    pub fn sub_sort(&self, s: &Sort<'ir>) -> bool {
        if s.modifiers.top || self.same(s) {
            return true;
        }
        match self.extends {
            Some(e) => e.sub_sort(s),
            None => false,
        }
    }
}

impl<'ir> Sort<'ir> {
    pub fn new(
        def_id: DefId,
        args: &'ir [GenArg<'ir>],
        modifiers: SortModifiers,
        extends: Option<&'ir Sort<'ir>>,
    ) -> Self {
        Self {
            def_id,
            args,
            modifiers,
            extends,
            unknown: false,
        }
    }

    /// Equal, where an unknown sort (also as a generic argument) is equal to every sort.
    fn same(&self, s: &Sort<'ir>) -> bool {
        if self.unknown || s.unknown {
            return true;
        }
        self.def_id == s.def_id
            && self.args.len() == s.args.len()
            && self.args.iter().zip(s.args).all(|(a, b)| match (a, b) {
                (GenArg::Sort(a), GenArg::Sort(b)) => a.same(b),
                (a, b) => a == b,
            })
    }

    /// An [unknown](Self::unknown) sort; `def_id` is only for messages.
    pub fn unknown(def_id: DefId) -> Self {
        Self {
            unknown: true,
            ..Self::new(
                def_id,
                &[],
                SortModifiers {
                    formula: false,
                    meta: false,
                    top: false,
                },
                None,
            )
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum GenArg<'ir> {
    Sort(Sort<'ir>),
    Term(Term<'ir>),
}

/// Checks the sorts of all terms and the types and stages of all cost expressions. The result
/// contains warnings as well; see [`CheckErr::is_warning`].
pub fn check_ir<'ir>(
    map: &'ir Map<'ir>,
    arena: &'ir DroplessArena,
    interner: &'ir Interner<Symbol>,
) -> Vec<CheckErr> {
    let mut checker = Checker::new(map, arena, interner);
    checker.visit_file(&map.file);
    checker.errors
}

#[derive(Debug, Clone, Copy)]
pub enum CheckErr {
    IncorrentNumberOfGenArgs(IrId, DefId),
    IncorrentNumberOfArgs(IrId, DefId),
    ArgKindMismatch(IrId, DefId, usize),
    ConstArgNotSubsort(IrId, DefId, usize),
    CallArgNotSubsort(IrId, DefId, usize),
    MultipleFormulaSorts(DefId, DefId),
    MissingFormulaSort(DefId),
    OperatorDoesNotUseFormula(DefId),
    FormulaUsedOutsideOperator(DefId, IrId),
    // --- cost language ---
    /// A type name that is not `Cost`, `Int`, `Float`, `Bool`, `Op`, `Sort` or `Term`.
    UnknownCostType(IrId),
    /// `Int<S>`: only `Term` takes a sort argument.
    CostTypeArgNotAllowed(IrId),
    /// (expression, expected, found)
    CostTypeMismatch(IrId, Ty, Ty),
    /// A term whose sort is not a subsort of the expected one.
    CostTermSortMismatch(IrId),
    /// (call, expected, found)
    CostArity(IrId, usize, usize),
    CostNotCallable(IrId),
    /// A cost function used without a call.
    CostNotAValue(IrId),
    CostBinderMisuse(IrId),
    CostGeneratorMisuse(IrId),
    CostRecursion(IrId),
    /// A `const` that needs more than the taclet.
    CostConstNotConstant(IrId, Stage),
    /// (ruleset, asserted, inferred): the body needs more than `\stage(...)` asserts. An error.
    StageExceedsAssertion(DefId, Stage, Stage),
    /// (ruleset, asserted, inferred): the body needs less than asserted. A warning.
    StageAssertionStronger(DefId, Stage, Stage),
    /// (reference, ruleset, expected, found)
    RuleSetArity(IrId, DefId, usize, usize),
    /// (reference, ruleset, argument index)
    RuleSetArgMismatch(IrId, DefId, usize),
    /// (extension, base): `extend` / `override` with a different parameter list.
    ExtendParamMismatch(DefId, DefId),
}

impl CheckErr {
    pub fn format(&self) -> String {
        match self {
            CheckErr::IncorrentNumberOfGenArgs(..) => {
                "Incorrect number of generic arguments.".to_string()
            }
            CheckErr::IncorrentNumberOfArgs(..) => "Incorrect number of arguments.".to_string(),
            CheckErr::ArgKindMismatch(..) => "Generic arguement mismatch".to_string(),
            CheckErr::ConstArgNotSubsort(..) => {
                "Const generic argument is not subsort of parameter sort".to_string()
            }
            CheckErr::CallArgNotSubsort(..) => "Call argument is not subsort".to_string(),
            CheckErr::MultipleFormulaSorts(..) => "Multiple formula sort definitions".to_string(),
            CheckErr::MissingFormulaSort(..) => "Missing formula sort".to_string(),
            CheckErr::OperatorDoesNotUseFormula(..) => "Operator does not use formula".to_string(),
            CheckErr::FormulaUsedOutsideOperator(..) => {
                "Formula used for predicate or function declaration".to_string()
            }
            CheckErr::UnknownCostType(..) => "Unknown type in the cost language".to_string(),
            CheckErr::CostTypeArgNotAllowed(..) => "Only `Term` takes a sort argument".to_string(),
            CheckErr::CostTypeMismatch(_, expected, found) => {
                format!("Type mismatch: expected {expected:?}, found {found:?}")
            }
            CheckErr::CostTermSortMismatch(..) => {
                "Term sort is not a subsort of the expected sort".to_string()
            }
            CheckErr::CostArity(_, expected, found) => {
                format!("Expected {expected} arguments, found {found}")
            }
            CheckErr::CostNotCallable(..) => "Not a function".to_string(),
            CheckErr::CostNotAValue(..) => "Cost function used without a call".to_string(),
            CheckErr::CostBinderMisuse(..) => {
                "Only `sum`, `any` and `all` take a binder `x in generator: body`, exactly one"
                    .to_string()
            }
            CheckErr::CostGeneratorMisuse(..) => {
                "A generator can only be used as `x in generator: ...`".to_string()
            }
            CheckErr::CostRecursion(..) => "Recursive cost function".to_string(),
            CheckErr::CostConstNotConstant(_, stage) => {
                format!("A `const` may only depend on constants, but this needs stage `{stage}`")
            }
            CheckErr::StageExceedsAssertion(_, asserted, found) => {
                format!("Body needs stage `{found}`, which exceeds the asserted stage `{asserted}`")
            }
            CheckErr::StageAssertionStronger(_, asserted, found) => format!(
                "Stage assertion `{asserted}` is stronger than needed; the body only needs `{found}`"
            ),
            CheckErr::RuleSetArity(_, _, expected, found) => {
                format!("Ruleset takes {expected} arguments, found {found}")
            }
            CheckErr::RuleSetArgMismatch(_, _, idx) => {
                format!("Argument {} does not match the ruleset parameter", idx + 1)
            }
            CheckErr::ExtendParamMismatch(..) => {
                "Parameter list differs from the extended ruleset".to_string()
            }
        }
    }

    /// Warnings do not make a theory invalid.
    pub fn is_warning(&self) -> bool {
        matches!(self, CheckErr::StageAssertionStronger(..))
    }

    pub fn id(&self) -> Option<IrId> {
        match self {
            CheckErr::IncorrentNumberOfGenArgs(ir_id, ..) => Some(*ir_id),
            CheckErr::IncorrentNumberOfArgs(ir_id, ..) => Some(*ir_id),
            CheckErr::ArgKindMismatch(ir_id, ..) => Some(*ir_id),
            CheckErr::ConstArgNotSubsort(ir_id, ..) => Some(*ir_id),
            CheckErr::CallArgNotSubsort(ir_id, ..) => Some(*ir_id),
            CheckErr::UnknownCostType(i)
            | CheckErr::CostTypeArgNotAllowed(i)
            | CheckErr::CostTypeMismatch(i, ..)
            | CheckErr::CostTermSortMismatch(i)
            | CheckErr::CostArity(i, ..)
            | CheckErr::CostNotCallable(i)
            | CheckErr::CostNotAValue(i)
            | CheckErr::CostBinderMisuse(i)
            | CheckErr::CostGeneratorMisuse(i)
            | CheckErr::CostRecursion(i)
            | CheckErr::CostConstNotConstant(i, ..)
            | CheckErr::RuleSetArity(i, ..)
            | CheckErr::RuleSetArgMismatch(i, ..)
            | CheckErr::FormulaUsedOutsideOperator(_, i) => Some(*i),
            _ => None,
        }
    }

    /// The declaration this result is about, for results without a node id.
    pub fn def_id(&self) -> Option<DefId> {
        match self {
            CheckErr::MultipleFormulaSorts(d, _)
            | CheckErr::MissingFormulaSort(d)
            | CheckErr::OperatorDoesNotUseFormula(d)
            | CheckErr::StageExceedsAssertion(d, ..)
            | CheckErr::StageAssertionStronger(d, ..)
            | CheckErr::ExtendParamMismatch(d, _) => Some(*d),
            _ => None,
        }
    }
}

struct Checker<'ir> {
    map: &'ir Map<'ir>,
    arena: &'ir DroplessArena,
    ir_id_to_sort: FxMap<IrId, Sort<'ir>>,
    def_id_args_to_sort: FxMap<(DefId, &'ir [GenArg<'ir>]), Sort<'ir>>,
    formula_sort: Option<SortDecl<'ir>>,
    errors: Vec<CheckErr>,
    interner: &'ir Interner<Symbol>,
    /// All ruleset declarations, to check the arguments of `\rulesets(...)` references.
    rule_sets: FxMap<DefId, RuleSetDecl<'ir>>,
    cost: costs::CostState<'ir>,
}

impl<'ir> Checker<'ir> {
    fn new(map: &'ir Map<'ir>, arena: &'ir DroplessArena, interner: &'ir Interner<Symbol>) -> Self {
        let mut rule_sets = FxMap::default();
        for item in map.items.values() {
            if let ItemKind::RuleSets(decls) = item.kind {
                for d in decls {
                    rule_sets.insert(d.id, *d);
                }
            }
        }
        Self {
            interner,
            rule_sets,
            cost: Default::default(),
            map,
            arena,
            ir_id_to_sort: Default::default(),
            def_id_args_to_sort: Default::default(),
            formula_sort: Default::default(),
            errors: Default::default(),
        }
    }

    fn term_sort(&mut self, t: &'ir Term<'ir>) -> Sort<'ir> {
        if let Some(s) = self.ir_id_to_sort.get(&t.id) {
            return *s;
        }

        let (path, args, subs) = match t.kind {
            TermKind::Path(path, generic_args) => (path, generic_args, None),
            TermKind::Call(path, generic_args, terms) => (path, generic_args, Some(terms)),
            TermKind::Num(_) => {
                // a meta argument (`var<int>(0)`); its sort is not a sort of the theory
                let s = Sort::unknown(ir::FILE_DEF_ID.to_def_id());
                self.ir_id_to_sort.insert(t.id, s);
                return s;
            }
        };
        let Res::Def(_, def_id) = path.res else {
            panic!("{t:?}")
        };
        let (params, sort_ref, arg_sort_refs) = match self.map.get_def(def_id) {
            Def::SchemaVar(SchemaVarDecl { sort, .. })
            | Def::GenParam(GenericParam {
                kind: GenericParamKind::Const { sort, .. },
                ..
            }) => (None, Some(sort), None),
            Def::FnDecl(FunctionDecl {
                params,
                sort_ref,
                arg_sort_refs,
                ..
            })
            | Def::OpDecl(OperatorDecl {
                params,
                sort_ref,
                arg_sort_refs,
                ..
            }) => (Some(params), Some(sort_ref), Some(arg_sort_refs)),
            Def::PredDecl(PredicateDecl {
                params,
                arg_sort_refs,
                ..
            }) => (Some(params), None, Some(arg_sort_refs)),
            d => panic!("Expected operator, got {d:?}"),
        };
        let args = self.convert_args(args);
        // the sorts of the declaration with the generic arguments substituted; omitted generic
        // arguments are inferred later, their parameters have an unknown sort here
        let mut subst = Vec::new();
        if let Some(params) = params {
            if !args.is_empty() {
                self.check_generic_args(t.id, def_id, args, params);
            }
            if args.len() == params.len() {
                subst.extend(params.iter().map(|p| p.id).zip(args.iter().copied()));
            }
        }

        match (subs, arg_sort_refs) {
            (None, None) => {}
            (Some(s), None) => {
                if !s.is_empty() {
                    self.errors
                        .push(CheckErr::IncorrentNumberOfArgs(t.id, def_id))
                }
            }
            (None, Some(a)) => {
                if !a.is_empty() {
                    self.errors
                        .push(CheckErr::IncorrentNumberOfArgs(t.id, def_id))
                }
            }
            (Some(subs), Some(srs)) => {
                if subs.len() != srs.len() {
                    self.errors
                        .push(CheckErr::IncorrentNumberOfArgs(t.id, def_id));
                }
                for (idx, (s, r)) in subs.iter().zip(srs.iter()).enumerate() {
                    let ts = self.term_sort(s);
                    let rs = self.ref_to_sort_in(r, &subst);
                    if !ts.sub_sort(&rs) {
                        self.errors
                            .push(CheckErr::CallArgNotSubsort(t.id, def_id, idx));
                    }
                }
            }
        }

        let sort = match sort_ref {
            Some(r) => self.ref_to_sort_in(r, &subst),
            // a predicate: a formula
            None => self.formula(def_id),
        };
        self.ir_id_to_sort.insert(t.id, sort);
        sort
    }

    /// The formula sort, the sort of a term of the predicate `pred`. Without a formula sort this
    /// reports [`CheckErr::MissingFormulaSort`] (once) and returns a placeholder that is
    /// compatible with every sort, to avoid follow-up errors.
    fn formula(&mut self, pred: DefId) -> Sort<'ir> {
        let found = self.formula_sort.or_else(|| {
            self.map.defs.values().find_map(|d| match d {
                Def::SortDecl(s) if s.modifiers.formula => Some(*s),
                _ => None,
            })
        });
        match found {
            Some(decl) => Sort::new(decl.id, &[], decl.modifiers, None),
            None => {
                if !self
                    .errors
                    .iter()
                    .any(|e| matches!(e, CheckErr::MissingFormulaSort(_)))
                {
                    self.errors.push(CheckErr::MissingFormulaSort(pred));
                }
                let modifiers = SortModifiers {
                    formula: true,
                    meta: false,
                    top: true,
                };
                Sort::new(pred, &[], modifiers, None)
            }
        }
    }

    fn check_generic_args(
        &mut self,
        ir_id: IrId,
        def_id: DefId,
        args: &'ir [GenArg<'ir>],
        params: &'ir [GenericParam<'ir>],
    ) {
        for (idx, (a, p)) in args.iter().zip(params.iter()).enumerate() {
            match (a, p.kind) {
                (GenArg::Sort(_), GenericParamKind::Sort) => {}
                (GenArg::Sort(_), GenericParamKind::Const { .. })
                | (GenArg::Term(_), GenericParamKind::Sort) => self
                    .errors
                    .push(CheckErr::ArgKindMismatch(ir_id, def_id, idx)),
                (GenArg::Term(term), GenericParamKind::Const { sort: sr, .. }) => {
                    let ts = self.term_sort(term);
                    let sort = self.ref_to_sort(sr);
                    if !ts.sub_sort(&sort) {
                        self.errors
                            .push(CheckErr::ConstArgNotSubsort(ir_id, def_id, idx));
                    }
                }
            }
        }
    }

    fn ref_to_sort(&mut self, r: &'ir SortRef<'ir>) -> Sort<'ir> {
        self.ref_to_sort_in(r, &[])
    }

    /// The sort `r` names, with the generic parameters in `subst` replaced by their arguments.
    /// Other generic parameters (an omitted argument, or a parameter of the declaration that is
    /// being checked) are [unknown](Sort::unknown).
    fn ref_to_sort_in(
        &mut self,
        r: &'ir SortRef<'ir>,
        subst: &[(DefId, GenArg<'ir>)],
    ) -> Sort<'ir> {
        let def_id = match r.path.res {
            Res::Def(DefKind::Sort, def_id) => def_id,
            Res::Def(DefKind::SortParam, p) => {
                return match subst.iter().find(|(q, _)| *q == p) {
                    Some((_, GenArg::Sort(s))) => *s,
                    _ => Sort::unknown(p),
                };
            }
            _ => panic!("Encountered error"),
        };
        let args = self.convert_args_in(r.args, subst);
        if let Some(e) = self.def_id_args_to_sort.get(&(def_id, args)) {
            return *e;
        }

        let decl = self.map.get_sort(def_id);
        if args.len() != decl.params.len() {
            self.errors
                .push(CheckErr::IncorrentNumberOfGenArgs(r.id, def_id));
        }
        let extends = if let Some((_, e)) = decl.extends {
            // `NeSeq<E> \extends Seq<E>`: the supersort of `NeSeq<int>` is `Seq<int>`
            let own: Vec<_> = if args.len() == decl.params.len() {
                decl.params
                    .iter()
                    .map(|p| p.id)
                    .zip(args.iter().copied())
                    .collect()
            } else {
                Vec::new()
            };
            let sup = self.ref_to_sort_in(e, &own);
            Some(&*self.arena.alloc(sup))
        } else {
            None
        };
        let result = Sort::new(def_id, args, decl.modifiers, extends);
        self.def_id_args_to_sort.insert((def_id, args), result);
        self.check_generic_args(r.id, def_id, args, decl.params);
        result
    }

    fn convert_args(&mut self, args: &'ir [GenericArg<'ir>]) -> &'ir [GenArg<'ir>] {
        self.convert_args_in(args, &[])
    }

    fn convert_args_in(
        &mut self,
        args: &'ir [GenericArg<'ir>],
        subst: &[(DefId, GenArg<'ir>)],
    ) -> &'ir [GenArg<'ir>] {
        self.arena.alloc_from_iter(args.iter().map(|a| match a {
            GenericArg::Sort(sort_ref) => GenArg::Sort(self.ref_to_sort_in(sort_ref, subst)),
            GenericArg::Const(term, _) => GenArg::Term(**term),
        }))
    }
}

impl<'ir> Visit<'ir> for Checker<'ir> {
    fn visit_sort_decl(&mut self, x: &'ir SortDecl<'ir>) {
        if x.modifiers.formula {
            if let Some(old) = self.formula_sort {
                self.errors
                    .push(CheckErr::MultipleFormulaSorts(x.id, old.id));
            }
            self.formula_sort = Some(*x);
        }
        visit_sort_decl(self, x);
    }

    fn visit_operator_decl(&mut self, x: &'ir OperatorDecl<'ir>) {
        // Must use formula sort as an arg; otherwise, why not just a function/predicate?
        if !x
            .arg_sort_refs
            .iter()
            .chain(iter::once(x.sort_ref))
            .any(|a| {
                let Res::Def(DefKind::Sort, did) = a.path.res else {
                    return false;
                };
                let Some(Def::SortDecl(decl)) = self.map.defs.get(&did) else {
                    return false;
                };
                decl.modifiers.formula
            })
        {
            self.errors.push(CheckErr::OperatorDoesNotUseFormula(x.id));
        }
        visit_operator_decl(self, x);
    }

    fn visit_predicate_decl(&mut self, x: &'ir PredicateDecl<'ir>) {
        // Must not use formula as arg; should be an operator, then
        for s in x.arg_sort_refs.iter().filter_map(|a| {
            let Res::Def(DefKind::Sort, did) = a.path.res else {
                return None;
            };
            let Some(Def::SortDecl(decl)) = self.map.defs.get(&did) else {
                return None;
            };
            if decl.modifiers.formula {
                Some(a.id)
            } else {
                None
            }
        }) {
            self.errors
                .push(CheckErr::FormulaUsedOutsideOperator(x.id, s));
        }
        visit_predicate_decl(self, x);
    }

    fn visit_function_decl(&mut self, x: &'ir FunctionDecl<'ir>) {
        // Must not use formula as arg or result; should be an operator, then
        for s in x
            .arg_sort_refs
            .iter()
            .chain(iter::once(x.sort_ref))
            .filter_map(|a| {
                let Res::Def(DefKind::Sort, did) = a.path.res else {
                    return None;
                };
                let Some(Def::SortDecl(decl)) = self.map.defs.get(&did) else {
                    return None;
                };
                if decl.modifiers.formula {
                    Some(a.id)
                } else {
                    None
                }
            })
        {
            self.errors
                .push(CheckErr::FormulaUsedOutsideOperator(x.id, s));
        }
        visit_function_decl(self, x);
    }

    fn visit_term(&mut self, x: &'ir Term<'ir>) {
        visit_term(self, x);
        self.term_sort(x);
    }

    fn visit_cost_item(&mut self, x: &'ir CostItem<'ir>) {
        self.check_cost_item(x);
    }

    fn visit_rule_set_decl(&mut self, x: &'ir RuleSetDecl<'ir>) {
        self.check_rule_set_decl(x);
    }

    fn visit_rule_set_ref(&mut self, x: &'ir RuleSetRef<'ir>) {
        self.check_rule_set_ref(x);
    }

    fn visit_item_id(&mut self, x: &'ir ir::ItemId) {
        self.visit_item(self.map.items[x]);
    }
}
