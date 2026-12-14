//! The cost model of a theory: its `\rulesets` and `\costs`, compiled per rule.
//!
//! For every rule, the bodies of the rulesets it belongs to are compiled into one expression
//! ([`CExpr`]): the ruleset's parameters are bound to the arguments of the rule's
//! `\rulesets(name(args))`, `const`s and `fn`s are inlined, and the cost of the rule is the sum
//! over its rulesets, as in KeY. A ruleset changed with `extend` adds the extension to what it
//! extends; `override` replaces everything before it (in file order).
//!
//! Folding happens per rule, so that what is known from the rule alone becomes a constant:
//! `branch_count`, `matched_assumes` (a candidate is always a complete match),
//! `different_assumes_and_find` of a rule without `\assumes`, `find_at_top_level` of a sequent
//! find, and so on. A rule whose cost folds to a number costs that for every candidate (as
//! [`RulesetCosts`](crate::RulesetCosts) did); one whose cost folds to `top` is not automatic.
//! The rest is evaluated per candidate (see the `eval` module), once, when the candidate is found.
//!
//! # What is supported
//!
//! The builtins of the `taclet`, `app` and `formula` stages that only read the candidate: `find`,
//! `find_formula`, `assumes`, `sub`, `inst`, `is_instantiated`, `matched_assumes`,
//! `different_assumes_and_find`, `different_replacewith_and_find`, `find_depth`,
//! `find_at_top_level`, `find_in_antec`, `branch_count`, `contains`, `eq`, `is_atom`,
//! `is_literal`, `has_op`, `term_smaller_than` (in the theory's [`TermOrder`]),
//! `literals_smaller_than`, `clauses_smaller_than` (and their `int_` variants), `matrix`, `binder_prefix`, `eliminable_quantifier`,
//! `splittable_quantified` (see the `quant` module), the shapes of integer terms and KeY's
//! arithmetic orders and comparisons (`is_int`, `is_polynomial`, `is_monomial`, `is_int_atom`,
//! `contains_product`, `is_int_literal`, `is_neg_literal`, `is_zero_literal`, `is_one_literal`,
//! `monomials_smaller_than`, `atoms_smaller_than`, `monomial_reducible`, `monomials_coprime`, `product_within`, `product_is`, `is_root`, `poly_lt`, `poly_leq`, `poly_eq`; see
//! [`dale_logic::arith_shape`]), `scale`, `min`,
//! `max`, `abs`, `directly_below_op_at_idx`, `not_below_quantifier`, `below_binder`,
//! `count_max_d_path`, `count_pos_d_path`,
//! `pure_pos_d_path`, `allowed_cut_position`, `contains_op`, `find_rightish`, `subsumed_modulus`, and `sum` / `any` / `all` over `sub_terms(t)`,
//! `left_spine(t, op)` (with a constant `op`), `super_terms(find)` and
//! `cut_positions(not, and, or, imp)`.
//!
//! Of the `sequent` and `history` stages (step 5): `predict_instance(f, t)` (see the `predict`
//! module), `polarity_occurrences(t, not, and, or, imp, equiv)` (KeY's tie-break of instances), `count_occurrences(t)` (how often `t` occurs
//! in the formulas of the sequent), the generators `sequent_formulas()`, `antec_formulas()` and
//! `succ_formulas()`, and the guards `no_duplicate_app` (veto if the rule was applied on the
//! branch with the same instantiation at the same find), `eq_no_duplicate_app` (the same; see
//! below) and `no_duplicate_app_mod_pos` (the same, at any find). `ruleset_applications` is how
//! many steps of the branch applied a rule of the ruleset whose cost it is in.
//!
//! KeY's `NonDuplicateAppFeature` compares the find by the identity of its sequent formula, so
//! a formula that was removed and added again counts as new; `EqNonDuplicateAppFeature` compares
//! it by the formula's term. Sequent formulas here are terms of a hash-consing pool and have no
//! identity apart from that, so both guards are the term comparison of
//! `EqNonDuplicateAppFeature`: `no_duplicate_app` vetoes slightly more than KeY's. As KeY adds
//! `NonDuplicateAppFeature` to every rule, rules that keep their find formula on some branch (an
//! `\add` without `\replacewith`, or no find at all) get `no_duplicate_app` even without the
//! guard in their ruleset. A rule whose cost needs one of them is *volatile*
//! ([`CostModel::is_volatile`]): its cost is computed on every goal.
//!
//! A ruleset with `instantiate t from triggers(src) { cost }` supplies the free schema variable
//! that `t` stands for ([`CostModel::instances`]): the terms that matching the triggers of `src`
//! (a quantified formula, usually `find`) against the goal yields, the first variable only (see
//! the [`matching`](crate::matching) module), each with the cost of the rule plus `cost`, both
//! with `t` bound. A rule may have one such clause and no other free schema variable.
//!
//! Rulesets with `instantiate t = value;` compute the free schema variables instead, one instance
//! per match. The value is a term of the match or a call of a term builder: `coeff_gcd`,
//! `divide_poly_down`, `divide_poly_up`, `monomial_column_op`, `reduce_monomials`,
//! `poly_div_coeff` (which also reads the equations of the antecedent), `equation` or
//! `root_bounds`. `instantiate t = value { for x in gen, ... if cond }` computes one instance for
//! every choice of the loop variables that satisfies `cond`, on every goal. Several clauses for the
//! same variable are alternatives, and equal terms count once.
//!
//! A rule whose cost needs anything else after folding is not automatic, and
//! [`CompiledCosts::diags`] says why (once per ruleset and builtin). That covers
//! `no_self_application`, `is_below`, `prefix_restriction`, `introduced_symbol_by`, `formula_added_by_rule`,
//! and `relevant_formulas`.
//!
//! TODO: `introduced_symbol_by`, `formula_added_by_rule`
//! and `relevant_formulas` need a definition first (and the first two a
//! way to name rules or rulesets in a cost expression, which the resolver does not have).

use std::collections::HashMap;
use std::sync::Arc;

use dale_logic::{
    Bindings, Find, Replace, Rule, RuleId, Sequent, SvId, TermIdx, TermOrder, TermPool,
};
use dale_syn::cost as catalogue;
use dale_syn::ir::{
    self, BinOp, CallArg, CostItemKind, Def, DefId, DefKind, Expr, ExprKind, ItemKind, Res,
    RuleSetDecl, RuleSetExt, UnOp,
};
use dale_theory::{Diag, Theory};

use crate::bounds;
use crate::cost::{Cost, CostCtx, CostModel, InstCtx, Instance};
use crate::eval::{self, B, CExpr, CutConns, Ev, Fold, Gen, IntShape, Loop, Val};
use crate::hash::{FxMap, FxSet};
use crate::matching::{Binding, InstCache};
use crate::triggers::{Trigger, TriggerOps};
use dale_logic::arith_shape::{PolyCmp, RootOps, Rounding};
use smallvec::SmallVec;

/// How the strategy treats a rule.
#[derive(Clone, Debug)]
enum RuleCost {
    /// Not automatic: no ruleset, a cost of `top`, or something unsupported.
    Manual,
    /// The same cost for every candidate.
    Const(Cost),
    /// Evaluated per candidate; `slots` locals. `volatile`: it reads the rest of the sequent or
    /// the history, so it is evaluated on every goal; `sequent`: it reads the rest of the
    /// sequent; `least`: no candidate costs less (if known, and only of a volatile cost);
    /// `unguarded`: if the cost only reads the history through its guards, the cost with the
    /// guards passing (see [`CostModel::always_top`]).
    Expr {
        expr: CExpr,
        slots: u32,
        volatile: bool,
        sequent: bool,
        least: Option<Cost>,
        unguarded: Option<CExpr>,
    },
}

/// The cost model given by the theory's own `\rulesets` and `\costs` (see the module docs).
#[derive(Clone, Debug)]
pub struct CompiledCosts {
    rules: Vec<RuleCost>,
    /// The term order of `term_smaller_than`.
    order: Arc<TermOrder>,
    diags: Vec<Diag>,
    /// Some cost reads the history.
    history: bool,
    /// Per rule: how its free schema variable is instantiated (`instantiate`).
    inst: Vec<Option<InstSpec>>,
    /// The roles of operators in trigger selection.
    trigger_ops: Arc<TriggerOps>,
}

/// The context of a cost for `cx` with `bindings`.
fn cost_ctx<'a>(cx: &'a InstCtx<'a>, pool: &'a TermPool, bindings: &'a Bindings) -> CostCtx<'a> {
    CostCtx {
        pool,
        rule_id: cx.rule_id,
        rule: cx.rule,
        seq: cx.seq,
        find: cx.find,
        bindings,
        hist: Some(cx.hist),
    }
}

/// How the free schema variables of a rule are instantiated.
#[derive(Clone, Debug)]
enum InstSpec {
    /// `instantiate t from triggers(src) { cost }`.
    Triggers(TriggerInst),
    /// `instantiate t = value;` and `instantiate t = value { for ... }`, possibly several: the
    /// variables are computed in order, each step seeing those bound before it. Steps for the same
    /// variable are alternatives. Without loops and alternatives, this is one instance (KeY's
    /// instantiation without retry).
    Computed {
        steps: Vec<ComputeStep>,
        /// The locals of the arguments.
        slots: u32,
    },
}

/// One `instantiate t = f(args) { for loops if cond }`.
#[derive(Clone, Debug)]
struct ComputeStep {
    sv: SvId,
    loops: Vec<Loop>,
    cond: Option<CExpr>,
    builder: Builder,
    args: Vec<CExpr>,
}

/// The builtins that build the term of an `instantiate t = value;`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Builder {
    /// Any other expression: its value, a term.
    Value,
    /// `equation(a, b, eq)`: the equation `a = b`.
    Equation,
    /// `root_bounds(f, eq, leq, geq, and, or)`: the solutions of `x^n REL l`
    /// ([`TermPool::root_bounds`]).
    RootBounds,
    /// `coeff_gcd(mono, poly)` (KeY's `CoeffGcdProjection`).
    CoeffGcd,
    /// `divide_poly_down(d, poly)`, `divide_poly_up(d, poly)`, `monomial_column_op(d, poly)`.
    DividePoly(Rounding),
    /// `reduce_monomials(dividend, divisor)` (KeY's `ReduceMonomialsProjection`).
    ReduceMonomials,
    /// `poly_div_coeff(num, denom, eq)`: the next quotient of a polynomial division, also modulo
    /// the equations (of `eq`) in the antecedent ([`TermPool::poly_div_coeff`]).
    PolyDivCoeff,
}

impl Builder {
    fn named(name: &str) -> Option<Builder> {
        Some(match name {
            "equation" => Builder::Equation,
            "root_bounds" => Builder::RootBounds,
            "coeff_gcd" => Builder::CoeffGcd,
            "divide_poly_down" => Builder::DividePoly(Rounding::Down),
            "divide_poly_up" => Builder::DividePoly(Rounding::Up),
            "monomial_column_op" => Builder::DividePoly(Rounding::MinRemainder),
            "reduce_monomials" => Builder::ReduceMonomials,
            "poly_div_coeff" => Builder::PolyDivCoeff,
            _ => return None,
        })
    }

    /// `find`: the term `\find` matched.
    fn build(
        self,
        pool: &mut TermPool,
        seq: &Sequent,
        find: Option<TermIdx>,
        args: &[Val],
    ) -> Option<TermIdx> {
        match (self, args) {
            (Builder::Value, &[Val::Term(t)]) => Some(t),
            (Builder::Equation, &[Val::Term(a), Val::Term(b), Val::Op(eq)]) => {
                pool.mk_plain(eq, a, b)
            }
            (
                Builder::RootBounds,
                &[
                    Val::Term(f),
                    Val::Op(eq),
                    Val::Op(leq),
                    Val::Op(geq),
                    Val::Op(and),
                    Val::Op(or),
                ],
            ) => pool.root_bounds(
                f,
                RootOps {
                    eq,
                    leq,
                    geq,
                    and,
                    or,
                },
            ),
            (Builder::CoeffGcd, &[Val::Term(a), Val::Term(b)]) => pool.coeff_gcd(a, b),
            (Builder::DividePoly(r), &[Val::Term(a), Val::Term(b)]) => {
                pool.divide_polynomial(a, b, r)
            }
            (Builder::ReduceMonomials, &[Val::Term(a), Val::Term(b)]) => {
                pool.reduce_monomials(a, b)
            }
            (Builder::PolyDivCoeff, &[Val::Term(num), Val::Term(denom), Val::Op(eq)]) => {
                let eqs: Vec<(TermIdx, TermIdx)> = seq
                    .antecedent()
                    .iter()
                    .filter(|&&f| pool[pool.op_of(f)].decl() == eq)
                    .filter_map(|&f| match *pool.subs_of(f) {
                        [l, r] => Some((l, r)),
                        _ => None,
                    })
                    .collect();
                pool.poly_div_coeff(num, denom, &eqs, find)
            }
            _ => None,
        }
    }
}

/// An `instantiate t from triggers(src) { cost }` of a rule's ruleset.
#[derive(Clone, Debug)]
struct TriggerInst {
    /// The free schema variable `t` stands for.
    sv: SvId,
    /// The formula whose triggers are matched.
    source: CExpr,
    /// The cost of an instance, on top of the cost of the rule (both with `t` bound).
    cost: CExpr,
    /// The locals of `source` and `cost`.
    slots: u32,
}

impl CompiledCosts {
    /// Compiles the costs of every rule of `th`.
    pub fn new(th: &Theory) -> Self {
        let mut c = Compiler::new(th);
        let mut inst = Vec::with_capacity(th.rules.len());
        let rules: Vec<RuleCost> = (0..th.rules.len())
            .map(|r| {
                let cost = c.rule(r);
                let spec = c.inst.take();
                inst.push(spec.filter(|_| !matches!(cost, RuleCost::Manual)));
                cost
            })
            .collect();
        let history = rules.iter().any(|r| match r {
            RuleCost::Expr { expr, .. } => expr.reads().history,
            _ => false,
        });
        CompiledCosts {
            rules,
            order: th.order.clone(),
            diags: c.diags,
            history,
            inst,
            trigger_ops: Arc::new(TriggerOps::new(&th.triggers)),
        }
    }

    /// Why rules are not automatic although they have a ruleset (unsupported builtins, ...).
    pub fn diags(&self) -> &[Diag] {
        &self.diags
    }

    /// The cost of every candidate of `rule`, if that does not depend on the candidate.
    pub fn const_cost(&self, rule: RuleId) -> Option<Cost> {
        match self.rules.get(rule as usize)? {
            RuleCost::Const(c) => Some(*c),
            _ => None,
        }
    }
}

impl CostModel for CompiledCosts {
    fn is_automatic(&self, rule: RuleId) -> bool {
        !matches!(self.rules.get(rule as usize), None | Some(RuleCost::Manual))
    }

    fn cost(&self, cx: &CostCtx<'_>) -> Cost {
        match &self.rules[cx.rule_id as usize] {
            RuleCost::Manual => Cost::TOP,
            RuleCost::Const(c) => *c,
            RuleCost::Expr { expr, slots, .. } => {
                let v = Ev::new(cx, &self.order, &self.trigger_ops, *slots).eval(expr);
                eval::to_cost(v).unwrap_or(Cost::TOP)
            }
        }
    }

    fn is_volatile(&self, rule: RuleId) -> bool {
        matches!(
            self.rules.get(rule as usize),
            Some(RuleCost::Expr { volatile: true, .. })
        )
    }

    /// The history is only read through `no_duplicate_app` and its kin, which ask about the
    /// steps that apply the rule itself.
    fn reads_sequent(&self, rule: RuleId) -> bool {
        matches!(
            self.rules.get(rule as usize),
            Some(RuleCost::Expr { sequent: true, .. })
        )
    }

    fn always_top(&self, cx: &CostCtx<'_>) -> bool {
        match &self.rules[cx.rule_id as usize] {
            RuleCost::Expr {
                unguarded: Some(expr),
                slots,
                ..
            } => {
                let v = Ev::new(cx, &self.order, &self.trigger_ops, *slots).eval(expr);
                eval::to_cost(v).is_none_or(|c| c.is_top())
            }
            _ => false,
        }
    }

    fn least_cost(&self, rule: RuleId) -> Option<Cost> {
        match self.rules.get(rule as usize) {
            Some(RuleCost::Expr { least, .. }) => *least,
            _ => None,
        }
    }

    fn needs_history(&self) -> bool {
        self.history
    }

    fn instantiates(&self, rule: RuleId) -> bool {
        matches!(self.inst.get(rule as usize), Some(Some(_)))
    }

    fn instances(
        &self,
        pool: &mut TermPool,
        cache: &mut InstCache,
        cx: &InstCtx<'_>,
        out: &mut Vec<Instance>,
    ) {
        // The instances themselves are not kept across goals: they read every formula of the
        // goal (the matches, the assumed literals of the predictions, the polarities of the
        // tie-break), and every step changes the goal. The matches of the base in each formula
        // are kept (`InstCache::trigger_matches`).
        // TODO: cache the joined matches of multi-triggers per tuple of formulas.
        let spec = match self.inst.get(cx.rule_id as usize) {
            Some(Some(InstSpec::Triggers(spec))) => spec,
            Some(Some(InstSpec::Computed { steps, slots })) => {
                self.computed_instances(pool, cx, steps, *slots, out);
                return;
            }
            _ => return,
        };
        let Val::Term(src) = Ev::new(
            &cost_ctx(cx, pool, cx.bindings),
            &self.order,
            &self.trigger_ops,
            spec.slots,
        )
        .eval(&spec.source) else {
            return;
        };
        let Some(set) = cache.triggers(pool, &self.trigger_ops, src) else {
            return;
        };
        let first = set.first_var();
        if set.universal & first == 0 {
            return;
        }
        let var = set.prefix - 1;
        // the matches, trigger by trigger, formula by formula: the cached lists of matches as
        // they are (`Src::Cached`), and the joined matches of multi-triggers (`Src::Joined`,
        // ranges of `joined`)
        let get = |b: &[(u32, TermIdx)], v: u32| b.iter().find(|&&(w, _)| w == v).map(|&(_, t)| t);
        enum Src<'m> {
            Cached(&'m [Binding]),
            Joined(std::ops::Range<usize>),
        }
        type Match = SmallVec<[(u32, TermIdx); 4]>;
        let mut srcs: Vec<Src> = Vec::new();
        let mut joined: Vec<Match> = Vec::new();
        // the matches of each trigger term (`trigger_terms`), formula by formula
        for (_, f) in cx.seq.iter() {
            cache.find_trigger_matches(pool, &self.trigger_ops, src, &set, f);
        }
        let cache = &*cache;
        type Lists<'m> = SmallVec<[&'m [Binding]; 4]>;
        let nterms = set
            .triggers
            .iter()
            .map(|t| match t {
                Trigger::Uni(_) => 1,
                Trigger::Multi { elements, .. } => elements.len(),
            })
            .sum();
        let mut slots: Vec<Lists> = vec![Lists::new(); nterms];
        for (_, f) in cx.seq.iter() {
            for (j, l) in cache.trigger_matches(src, f) {
                slots[*j as usize].push(l);
            }
        }
        let mut slots = slots.into_iter();
        for tr in &set.triggers {
            match tr {
                Trigger::Uni(_) => {
                    srcs.extend(
                        slots
                            .next()
                            .unwrap_or_default()
                            .into_iter()
                            .map(Src::Cached),
                    );
                }
                Trigger::Multi { elements, .. } => {
                    // each element's matches, formula by formula
                    let lists: Vec<Lists> = (&mut slots).take(elements.len()).collect();
                    // an element with the first variable offers its terms on its own
                    for (e, l) in elements.iter().zip(&lists) {
                        if e.vars & first != 0 {
                            srcs.extend(l.iter().copied().map(Src::Cached));
                        }
                    }
                    // and the matches of all elements that agree, joined, for the prediction
                    let mut part: Vec<Match> = vec![Match::new()];
                    for l in &lists {
                        let mut next = Vec::new();
                        'join: for c in &part {
                            for b in l.iter().flat_map(|l| l.iter()) {
                                if b.iter().all(|&(v, t)| get(c, v).is_none_or(|u| u == t)) {
                                    let mut m = c.clone();
                                    m.extend(
                                        b.iter().copied().filter(|&(v, _)| get(c, v).is_none()),
                                    );
                                    next.push(m);
                                    if next.len() >= MAX_JOINED {
                                        break 'join;
                                    }
                                }
                            }
                        }
                        part = next;
                        if part.is_empty() {
                            break;
                        }
                    }
                    let from = joined.len();
                    for mut m in part {
                        if get(&m, var).is_some() {
                            m.sort_unstable_by_key(|&(v, _)| v);
                            joined.push(m);
                        }
                    }
                    if joined.len() > from {
                        srcs.push(Src::Joined(from..joined.len()));
                    }
                }
            }
        }
        // the terms, in the order found, each with every match it came from (all are predicted
        // below and the cheapest counts, so none may be dropped)
        let mut terms: Vec<TermIdx> = Vec::new();
        let mut found: FxMap<TermIdx, Vec<&[(u32, TermIdx)]>> = FxMap::default();
        for s in &srcs {
            let list: &[Binding];
            let own: &[Match];
            match s {
                Src::Cached(l) => (list, own) = (l, &[]),
                Src::Joined(r) => (list, own) = (&[], &joined[r.clone()]),
            }
            for b in list
                .iter()
                .map(|b| &b[..])
                .chain(own.iter().map(|m| &m[..]))
            {
                if let Some(t) = get(b, var) {
                    found
                        .entry(t)
                        .or_insert_with(|| {
                            terms.push(t);
                            Vec::new()
                        })
                        .push(b);
                }
            }
        }
        for t in terms {
            let mut b = cx.bindings.clone();
            if b.set(pool, cx.rule, spec.sv, t).is_err() {
                continue;
            }
            let c = cost_ctx(cx, pool, &b);
            let base = self.cost(&c);
            if base.is_top() {
                continue;
            }
            // the cheapest of the predictions with the matches the term came from (KeY keeps
            // the cheapest offer of an instance, `Instantiation.record`); matches that bind the
            // same variables of the matrix to the same terms predict the same, so each such
            // restriction is evaluated once
            // (These predictions can't be pruned by skipping matches: on PUZ031p1 every match
            // binds only variables of literals the goal can decide, and few close. What the goal
            // decides of each literal is cached instead, see `predict::Assumed`.)
            let mut extra = Cost::TOP;
            let mut tried: FxSet<SmallVec<[(u32, TermIdx); 4]>> = FxSet::default();
            for &m in &found[&t] {
                let key: SmallVec<[(u32, TermIdx); 4]> =
                    m.iter().copied().filter(|&(v, _)| v < var).collect();
                if !tried.insert(key) {
                    continue;
                }
                let e = eval::to_cost(
                    Ev::new(&c, &self.order, &self.trigger_ops, spec.slots)
                        .with_polarities(&cache.polarities)
                        .with_assumed(&cache.assumed)
                        .with_trigger_match(src, m)
                        .eval(&spec.cost),
                )
                .unwrap_or(Cost::TOP);
                extra = extra.min(e);
            }
            out.push(Instance {
                terms: vec![(spec.sv, t)],
                cost: base + extra,
            });
        }
    }
}

impl CompiledCosts {
    /// The instances of `instantiate t = value` steps whose cost (with all variables bound) is not
    /// `top`: every combination of the terms the steps compute for each variable that fits, each
    /// once, in the order they are found.
    fn computed_instances(
        &self,
        pool: &mut TermPool,
        cx: &InstCtx<'_>,
        steps: &[ComputeStep],
        slots: u32,
        out: &mut Vec<Instance>,
    ) {
        let mut found = vec![(cx.bindings.clone(), Vec::new())];
        for (i, s) in steps.iter().enumerate() {
            if steps[..i].iter().any(|p| p.sv == s.sv) {
                continue;
            }
            let mut next = Vec::new();
            for (b, terms) in found {
                let mut seen: FxSet<TermIdx> = FxSet::default();
                for alt in steps[i..].iter().filter(|a| a.sv == s.sv) {
                    for t in self.step_values(pool, cx, &b, alt, slots) {
                        let mut b = b.clone();
                        if seen.insert(t) && b.set(pool, cx.rule, s.sv, t).is_ok() {
                            let mut terms = terms.clone();
                            terms.push((s.sv, t));
                            next.push((b, terms));
                        }
                    }
                }
            }
            found = next;
        }
        for (b, terms) in found {
            let cost = self.cost(&cost_ctx(cx, pool, &b));
            if !cost.is_top() {
                out.push(Instance { terms, cost });
            }
        }
    }

    /// The terms `step` computes with the bindings `b`: one for every choice of its loop variables
    /// that passes its condition (and for which the value is defined).
    fn step_values(
        &self,
        pool: &mut TermPool,
        cx: &InstCtx<'_>,
        b: &Bindings,
        step: &ComputeStep,
        slots: u32,
    ) -> Vec<TermIdx> {
        // the arguments first: building terms needs the pool
        let mut calls: Vec<SmallVec<[Val; 6]>> = Vec::new();
        let find = {
            let c = cost_ctx(cx, pool, b);
            let mut ev = Ev::new(&c, &self.order, &self.trigger_ops, slots);
            ev.for_each(&step.loops, &mut |ev| {
                if step
                    .cond
                    .as_ref()
                    .is_none_or(|c| ev.eval(c) == Val::Bool(true))
                {
                    calls.push(step.args.iter().map(|a| ev.eval(a)).collect());
                }
            });
            match ev.eval(&CExpr::Call(B::Find, Box::new([]))) {
                Val::Term(t) => Some(t),
                _ => None,
            }
        };
        calls
            .iter()
            .filter_map(|args| step.builder.build(pool, cx.seq, find, args))
            .collect()
    }
}

/// The joined matches of a multi-trigger kept per trigger.
const MAX_JOINED: usize = 256;

// ---------------------------------------------------------------------------------------------

type IrRule = ir::Rule<'static>;
type IrExpr = Expr<'static>;

struct Compiler<'t> {
    th: &'t Theory,
    map: &'static ir::Map<'static>,
    /// Per ruleset (the original declaration): the declarations whose bodies add up to its cost,
    /// the original or the last `override` first.
    chains: HashMap<DefId, Vec<&'static RuleSetDecl<'static>>>,
    ir_rules: HashMap<DefId, &'static IrRule>,
    diags: Vec<Diag>,
    reported: Vec<(DefId, String)>,
    // per rule
    rule: Option<(&'t Rule, &'static IrRule)>,
    env: HashMap<DefId, CExpr>,
    slots: u32,
    depth: u32,
    /// The rule's `instantiate`, once compiled.
    inst: Option<InstSpec>,
    /// The rules of every ruleset (the original declaration).
    members: HashMap<DefId, Vec<RuleId>>,
    /// The rules of the ruleset whose cost is compiled.
    set_rules: Vec<RuleId>,
    /// The value of every option: its default or what the problem's `\settings` choose.
    options: HashMap<DefId, DefId>,
}

fn is_top(e: &CExpr) -> bool {
    matches!(e, CExpr::Lit(Val::Cost(c)) if c.is_top())
}

/// A value that can be used in place of its expression without evaluating it twice.
fn trivial(e: &CExpr) -> bool {
    matches!(e, CExpr::Lit(_) | CExpr::Local(_) | CExpr::Sv(_))
}

impl<'t> Compiler<'t> {
    fn new(th: &'t Theory) -> Self {
        let mut chains: HashMap<DefId, Vec<&'static RuleSetDecl<'static>>> = HashMap::new();
        let mut ir_rules: HashMap<DefId, &'static IrRule> = HashMap::new();
        for item in th.items() {
            match item.kind {
                ItemKind::RuleSets(ds) => {
                    for d in ds {
                        match (d.ext, d.base) {
                            (None, _) => {
                                chains.insert(d.id, vec![d]);
                            }
                            (Some(ext), Some(Res::Def(DefKind::RuleSet, base))) => {
                                let ch = chains.entry(base).or_default();
                                if ext == RuleSetExt::Override {
                                    ch.clear();
                                }
                                ch.push(d);
                            }
                            _ => {}
                        }
                    }
                }
                ItemKind::Rules(rs) => {
                    for r in rs {
                        ir_rules.insert(r.id, r);
                    }
                }
                _ => {}
            }
        }
        let mut members: HashMap<DefId, Vec<RuleId>> = HashMap::new();
        for (i, info) in th.info.iter().enumerate() {
            let refs = ir_rules.get(&info.def).and_then(|r| r.rule_sets);
            for x in refs.map_or(&[][..], |(_, refs)| refs) {
                if let Res::Def(DefKind::RuleSet, base) = x.path.res {
                    members.entry(base).or_default().push(i as RuleId);
                }
            }
        }
        Compiler {
            th,
            map: th.parsed.map,
            chains,
            ir_rules,
            members,
            set_rules: Vec::new(),
            diags: Vec::new(),
            reported: Vec::new(),
            rule: None,
            env: HashMap::new(),
            slots: 0,
            depth: 0,
            inst: None,
            options: th.parsed.map.option_values().into_iter().collect(),
        }
    }

    fn name(&self, s: dale_util::symbol::Symbol) -> &'t str {
        self.th.name(s)
    }

    fn rule(&mut self, r: usize) -> RuleCost {
        let info = &self.th.info[r];
        let Some(&ir_rule) = self.ir_rules.get(&info.def) else {
            return RuleCost::Manual;
        };
        let Some((_, refs)) = ir_rule.rule_sets else {
            return RuleCost::Manual;
        };
        self.rule = Some((&self.th.rules[r], ir_rule));
        self.slots = 0;
        let mut total: Option<CExpr> = None;
        let mut unsupported = false;
        for x in refs {
            let Res::Def(DefKind::RuleSet, base) = x.path.res else {
                continue;
            };
            let Some(chain) = self.chains.get(&base).cloned() else {
                continue;
            };
            self.set_rules = self.members.get(&base).cloned().unwrap_or_default();
            let e = self.rule_set_ref(x, &chain);
            let mut names = Vec::new();
            e.unsupported(&mut names);
            if !names.is_empty() {
                unsupported = true;
                for n in names {
                    self.report(base, &chain, n);
                }
                continue;
            }
            total = Some(match total {
                None => e,
                Some(t) => self.bin(BinOp::Add, t, e),
            });
        }
        match &mut self.inst {
            Some(InstSpec::Triggers(i)) => i.slots = self.slots,
            Some(InstSpec::Computed { slots, .. }) => *slots = self.slots,
            None => {}
        }
        // every free schema variable must be computed
        if let Some(InstSpec::Computed { steps, .. }) = &self.inst {
            let (rule, _) = self.rule.expect("in a rule");
            let missing = rule
                .free_svs()
                .iter()
                .any(|sv| !steps.iter().any(|s| s.sv == *sv));
            if missing {
                self.diags.push(Diag::new(
                    Some(info.span),
                    format!(
                        "rule `{}` has free schema variables that no `instantiate` computes; the rule is not applied automatically",
                        self.name(info.name)
                    ),
                ));
                self.inst = None;
                unsupported = true;
            }
        }
        self.rule = None;
        self.env.clear();
        let Some(total) = total.filter(|_| !unsupported) else {
            return RuleCost::Manual;
        };
        let total = self.implicit_no_duplicate_app(&self.th.rules[r], total);
        match total.as_lit() {
            Some(v) => match eval::to_cost(v) {
                Some(c) if c.is_top() => RuleCost::Manual,
                Some(c) => RuleCost::Const(c),
                None => {
                    self.diags.push(Diag::new(
                        Some(info.span),
                        format!(
                            "the cost of rule `{}` is not a number; the rule is not applied automatically",
                            self.name(info.name)
                        ),
                    ));
                    RuleCost::Manual
                }
            },
            None => {
                let r = total.reads();
                RuleCost::Expr {
                    volatile: r.sequent || r.history,
                    sequent: r.sequent,
                    least: (r.sequent || r.history)
                        .then(|| bounds::least(&total))
                        .flatten(),
                    unguarded: (r.history && !r.sequent).then(|| total.without_guards()),
                    expr: total,
                    slots: self.slots,
                }
            }
        }
    }

    fn report(&mut self, base: DefId, chain: &[&RuleSetDecl<'static>], what: String) {
        if self.reported.iter().any(|(b, w)| *b == base && *w == what) {
            return;
        }
        let decl = chain.first().copied();
        let rs = decl.map_or("?", |d| self.name(d.name.name));
        self.diags.push(Diag::new(
            decl.map(|d| d.span),
            format!(
                "ruleset `{rs}` uses {what}, which the strategy does not support yet; its rules are not applied automatically"
            ),
        ));
        self.reported.push((base, what));
    }

    /// KeY adds `NonDuplicateAppFeature` to the cost of every rule. It compares the find by the
    /// identity of its sequent formula, so it can only veto where the find formula survives the
    /// step: on a branch that has no `\replacewith`, or for a rule without find (compared by the
    /// instantiation alone). Those rules get the guard `no_duplicate_app` here, unless their cost
    /// is `top` or has a guard of that kind already. A rule that replaces its find on every
    /// branch leaves its cost alone, so it stays as cheap as it was.
    fn implicit_no_duplicate_app(&self, rule: &Rule, total: CExpr) -> CExpr {
        let keeps_find = rule
            .goals()
            .iter()
            .any(|g| matches!(g.replace, Replace::Nothing));
        let mut guarded = false;
        total.walk(&mut |e| {
            guarded |= matches!(e, CExpr::Call(B::NotApplied | B::NotAppliedModPos, _));
        });
        if !keeps_find || guarded || is_top(&total) {
            return total;
        }
        CExpr::If(
            Box::new(CExpr::Call(B::NotApplied, Box::new([]))),
            Box::new(total),
            Box::new(CExpr::Lit(Val::Cost(Cost::TOP))),
        )
    }

    /// The cost of one `\rulesets(name(args))` of the current rule.
    fn rule_set_ref(
        &mut self,
        x: &'static ir::RuleSetRef<'static>,
        chain: &[&'static RuleSetDecl<'static>],
    ) -> CExpr {
        let args: Vec<CExpr> = x.args.iter().map(|a| self.expr(a)).collect();
        let mut sum: Option<CExpr> = None;
        for d in chain {
            let params: Vec<DefId> = d.params.iter().map(|p| p.id).collect();
            let mut e = self.with_params(&params, args.clone(), |c| c.expr(d.body));
            if let Some(i) = &d.instantiate
                && let Some(err) = self.instantiate(&params, &args, i)
            {
                e = CExpr::Unsupported(err);
            }
            // (nothing to instantiate if the cost is `top` anyway, e.g. because of an option)
            if !d.computes.is_empty() && !is_top(&e) {
                match self.computes(&params, &args, d.computes) {
                    // the cost of the match is only evaluated once all its variables are bound
                    // (with them unbound, it only decides whether to instantiate at all)
                    Ok(svs) => {
                        for sv in svs.into_iter().rev() {
                            e = CExpr::If(
                                Box::new(CExpr::Call(B::IsInstantiated, Box::new([CExpr::Sv(sv)]))),
                                Box::new(e),
                                Box::new(CExpr::Lit(Val::Int(0))),
                            );
                        }
                    }
                    Err(err) => e = CExpr::Unsupported(err),
                }
            }
            // a guard vetoes: the cost is `top` unless it passes (nothing to veto if it is `top`
            // anyway)
            let top = is_top(&e);
            for g in d.guards.iter().rev().filter(|_| !top) {
                let n = g.segments.last().map_or("?", |s| self.name(s.ident.name));
                let pass = match n {
                    // formulas have no identity apart from their term, so KeY's
                    // `NonDuplicateAppFeature` and `EqNonDuplicateAppFeature` coincide
                    "no_duplicate_app" | "eq_no_duplicate_app" => {
                        CExpr::Call(B::NotApplied, Box::new([]))
                    }
                    "no_duplicate_app_mod_pos" => CExpr::Call(B::NotAppliedModPos, Box::new([])),
                    n => CExpr::Unsupported(format!("the guard `{n}`")),
                };
                e = CExpr::If(
                    Box::new(pass),
                    Box::new(e),
                    Box::new(CExpr::Lit(Val::Cost(Cost::TOP))),
                );
            }
            if let Some(s) = sum.take() {
                e = self.bin(BinOp::Add, s, e);
            }
            sum = Some(e);
        }
        sum.unwrap_or(CExpr::Lit(Val::Err))
    }

    /// Compiles the `instantiate t = value;` of a ruleset into [`Compiler::inst`]: the free
    /// schema variables it computes (those the rule has bound already are left alone), or the
    /// reason if the strategy cannot do it.
    fn computes(
        &mut self,
        params: &[DefId],
        args: &[CExpr],
        computes: &'static [ir::Compute<'static>],
    ) -> Result<Vec<SvId>, String> {
        let (rule, _) = self.rule.expect("costs are compiled per rule");
        // arguments that are not trivial would need `let` slots around the value
        let args: Vec<CExpr> = args
            .iter()
            .map(|a| {
                if trivial(a) {
                    a.clone()
                } else {
                    CExpr::Unsupported(
                        "`instantiate t = ...` with a computed ruleset argument".into(),
                    )
                }
            })
            .collect();
        let mut new = Vec::new();
        let mut svs = Vec::new();
        for c in computes {
            let var = self.with_params(params, args.clone(), |cc| cc.expr(c.var));
            let sv = match var {
                CExpr::Sv(sv) => sv,
                _ => {
                    return Err(
                        "`instantiate t = ...` with something other than a schema variable of the rule"
                            .into(),
                    );
                }
            };
            if !rule.is_free(sv) {
                continue;
            }
            let supported = |e: CExpr| {
                let mut names = Vec::new();
                e.unsupported(&mut names);
                names.into_iter().next().map_or(Ok(e), Err)
            };
            let mut loops = Vec::new();
            for l in c.loops {
                // the definitions are unique, so the loop variables can stay in scope
                let mut generator = None;
                let arg =
                    self.with_params(params, args.clone(), |cc| match cc.generator(l.generator) {
                        Ok((arg, g)) => {
                            generator = Some(g);
                            arg
                        }
                        Err(e) => e,
                    });
                let arg = supported(arg)?;
                let Some(generator) = generator else {
                    return Err(
                        "an `instantiate` loop over something other than a generator".into(),
                    );
                };
                let slot = self.slot();
                self.env.insert(l.def, CExpr::Local(slot));
                loops.push(Loop {
                    slot,
                    generator,
                    arg,
                });
            }
            let cond = match c.cond {
                Some(e) => Some(supported(
                    self.with_params(params, args.clone(), |cc| cc.expr(e)),
                )?),
                None => None,
            };
            let call = match c.value.kind {
                ExprKind::Call(p, call_args) => match p.res {
                    Res::Builtin(s) => Builder::named(self.name(s)).map(|b| (b, call_args)),
                    _ => None,
                },
                _ => None,
            };
            let mut cargs = Vec::new();
            let builder = match call {
                Some((builder, call_args)) => {
                    for a in call_args {
                        let CallArg::Expr(a) = a else {
                            return Err("`instantiate t = ...` with a binder argument".into());
                        };
                        cargs.push(supported(
                            self.with_params(params, args.clone(), |cc| cc.expr(a)),
                        )?);
                    }
                    builder
                }
                None => {
                    cargs.push(supported(
                        self.with_params(params, args.clone(), |cc| cc.expr(c.value)),
                    )?);
                    Builder::Value
                }
            };
            new.push(ComputeStep {
                sv,
                loops,
                cond,
                builder,
                args: cargs,
            });
            if !svs.contains(&sv) {
                svs.push(sv);
            }
        }
        if new.is_empty() {
            return Ok(svs);
        }
        match &mut self.inst {
            None => {
                self.inst = Some(InstSpec::Computed {
                    steps: new,
                    slots: 0,
                })
            }
            Some(InstSpec::Computed { steps, .. }) => steps.extend(new),
            Some(InstSpec::Triggers(_)) => {
                return Err(
                    "`instantiate t = ...` and `instantiate t from ...` for the same rule".into(),
                );
            }
        }
        Ok(svs)
    }

    /// Compiles `instantiate t from triggers(src) { cost }` into [`Compiler::inst`]; the reason
    /// if the strategy cannot do it.
    fn instantiate(
        &mut self,
        params: &[DefId],
        args: &[CExpr],
        i: &'static ir::Instantiate<'static>,
    ) -> Option<String> {
        let (rule, _) = self.rule.expect("costs are compiled per rule");
        let var = self.with_params(params, args.to_vec(), |c| c.expr(i.var));
        let sv = match var {
            CExpr::Sv(sv) if rule.is_free(sv) => sv,
            _ => {
                return Some(
                    "`instantiate` with something other than a free schema variable of the rule"
                        .into(),
                );
            }
        };
        if rule.free_svs().len() > 1 {
            return Some("`instantiate` for a rule with more than one free schema variable".into());
        }
        if self.inst.is_some() {
            return Some("two `instantiate`s for the same rule".into());
        }
        let ExprKind::Call(p, [CallArg::Expr(src)]) = i.generator.kind else {
            return Some("an `instantiate` generator other than `triggers(t)`".into());
        };
        let triggers = matches!(p.res, Res::Builtin(s) if self.name(s) == "triggers");
        if !triggers {
            return Some("an `instantiate` generator other than `triggers(t)`".into());
        }
        let source = self.with_params(params, args.to_vec(), |c| c.expr(src));
        let cost = self.with_params(params, args.to_vec(), |c| c.expr(i.cost));
        let mut names = Vec::new();
        source.unsupported(&mut names);
        cost.unsupported(&mut names);
        if let Some(n) = names.into_iter().next() {
            return Some(n);
        }
        self.inst = Some(InstSpec::Triggers(TriggerInst {
            sv,
            source,
            cost,
            slots: 0,
        }));
        None
    }

    /// Binds `params` to `args` (through `let` slots where an argument is not trivial) while
    /// compiling `body`.
    fn with_params(
        &mut self,
        params: &[DefId],
        args: Vec<CExpr>,
        body: impl FnOnce(&mut Self) -> CExpr,
    ) -> CExpr {
        let mut lets = Vec::new();
        let mut saved = Vec::new();
        for (p, a) in params.iter().zip(args) {
            let v = if trivial(&a) {
                a
            } else {
                let s = self.slot();
                lets.push((s, a));
                CExpr::Local(s)
            };
            saved.push((*p, self.env.insert(*p, v)));
        }
        let mut e = body(self);
        for (p, old) in saved.into_iter().rev() {
            match old {
                Some(v) => self.env.insert(p, v),
                None => self.env.remove(&p),
            };
        }
        for (s, v) in lets.into_iter().rev() {
            e = self.let_(s, v, e);
        }
        e
    }

    fn slot(&mut self) -> u32 {
        self.slots += 1;
        self.slots - 1
    }

    // ------------------------------------------------------------------------------------------
    // Expressions
    // ------------------------------------------------------------------------------------------

    fn expr(&mut self, e: &'static IrExpr) -> CExpr {
        match e.kind {
            ExprKind::Int(i) => CExpr::Lit(Val::Int(i)),
            ExprKind::Float(f) => CExpr::Lit(Val::Float(f)),
            ExprKind::Top => CExpr::Lit(Val::Cost(Cost::TOP)),
            ExprKind::Path(p) => self.path(p.res),
            ExprKind::Call(p, args) => self.call(p.res, args),
            ExprKind::Unary(op, x) => {
                let x = self.expr(x);
                match (op, x.as_lit()) {
                    (UnOp::Neg, Some(v)) => CExpr::Lit(eval::unary_neg(v)),
                    (UnOp::Not, Some(v)) => CExpr::Lit(eval::unary_not(v)),
                    (UnOp::Neg, None) => CExpr::Neg(Box::new(x)),
                    (UnOp::Not, None) => CExpr::Not(Box::new(x)),
                }
            }
            ExprKind::Binary(op, a, b) => {
                let a = self.expr(a);
                let b = self.expr(b);
                self.bin(op, a, b)
            }
            ExprKind::If(c, a, b) => {
                let c = self.expr(c);
                match c.as_lit() {
                    Some(Val::Bool(true)) => self.expr(a),
                    Some(Val::Bool(false)) => self.expr(b),
                    Some(_) => CExpr::Lit(Val::Err),
                    None => {
                        let a = self.expr(a);
                        let b = self.expr(b);
                        CExpr::If(Box::new(c), Box::new(a), Box::new(b))
                    }
                }
            }
            ExprKind::Let {
                def, value, body, ..
            } => {
                let v = self.expr(value);
                self.with_params(&[def], vec![v], |c| c.expr(body))
            }
        }
    }

    fn bin(&mut self, op: BinOp, a: CExpr, b: CExpr) -> CExpr {
        match (op, a.as_lit(), b.as_lit()) {
            (_, Some(x), Some(y)) => CExpr::Lit(eval::binary(op, x, y)),
            (_, Some(Val::Err), _) => CExpr::Lit(Val::Err),
            // short circuits, as in evaluation
            (BinOp::And, Some(Val::Bool(false)), _) => CExpr::Lit(Val::Bool(false)),
            (BinOp::Or, Some(Val::Bool(true)), _) => CExpr::Lit(Val::Bool(true)),
            // `true && b` is `b` (the checker made sure that `b` is a boolean)
            (BinOp::And, Some(Val::Bool(true)), _) | (BinOp::Or, Some(Val::Bool(false)), _) => b,
            _ => CExpr::Bin(op, Box::new(a), Box::new(b)),
        }
    }

    fn let_(&mut self, s: u32, v: CExpr, body: CExpr) -> CExpr {
        if body.as_lit().is_some() {
            body
        } else {
            CExpr::Let(s, Box::new(v), Box::new(body))
        }
    }

    fn path(&mut self, res: Res) -> CExpr {
        match res {
            Res::Builtin(sym) => {
                let name = self.name(sym);
                if catalogue::builtin(name).is_some() {
                    self.builtin(name, Vec::new())
                } else {
                    CExpr::Lit(Val::Err)
                }
            }
            Res::Def(DefKind::CostConst, id) => match self.map.get_def(id) {
                Def::CostItem(ir::CostItem {
                    kind: CostItemKind::Const { value, .. },
                    ..
                }) => self.nested(|c| c.expr(value)),
                _ => CExpr::Lit(Val::Err),
            },
            Res::Def(DefKind::CostParam | DefKind::CostLocal, id) => {
                self.env.get(&id).cloned().unwrap_or(CExpr::Lit(Val::Err))
            }
            Res::Def(DefKind::SchemaVar, id) => match self.rule {
                Some((_, r)) => r
                    .schema_vars
                    .iter()
                    .position(|sv| sv.id == id)
                    .map_or(CExpr::Lit(Val::Err), |i| CExpr::Sv(SvId(i as u32))),
                None => CExpr::Lit(Val::Err),
            },
            Res::Def(DefKind::Operator | DefKind::Fn | DefKind::Pred, id) => self
                .th
                .op_decl_of(id)
                .map_or(CExpr::Lit(Val::Err), |o| CExpr::Lit(Val::Op(o))),
            // an option is its value for this proof, so `option == value` folds to a constant
            Res::Def(DefKind::CostOption, id) => self
                .options
                .get(&id)
                .map_or(CExpr::Lit(Val::Err), |&v| CExpr::Lit(Val::Opt(v))),
            Res::Def(DefKind::CostOptionValue, id) => CExpr::Lit(Val::Opt(id)),
            _ => CExpr::Lit(Val::Err),
        }
    }

    /// Guards against runaway inlining (the checker rejects recursion already).
    fn nested(&mut self, f: impl FnOnce(&mut Self) -> CExpr) -> CExpr {
        if self.depth > 64 {
            return CExpr::Unsupported("nesting of cost functions deeper than 64".into());
        }
        self.depth += 1;
        let e = f(self);
        self.depth -= 1;
        e
    }

    fn call(&mut self, res: Res, args: &'static [CallArg<'static>]) -> CExpr {
        match res {
            Res::Builtin(sym) => {
                let name = self.name(sym);
                if let [CallArg::Binder(bd)] = args {
                    return self.binder(name, bd);
                }
                let mut xs = Vec::with_capacity(args.len());
                for a in args {
                    match a {
                        CallArg::Expr(e) => xs.push(self.expr(e)),
                        CallArg::Binder(_) => return CExpr::Lit(Val::Err),
                    }
                }
                self.builtin(name, xs)
            }
            Res::Def(DefKind::CostFn, id) => {
                let Def::CostItem(ir::CostItem {
                    kind: CostItemKind::Fn { params, body, .. },
                    ..
                }) = self.map.get_def(id)
                else {
                    return CExpr::Lit(Val::Err);
                };
                let mut xs = Vec::with_capacity(args.len());
                for a in args {
                    match a {
                        CallArg::Expr(e) => xs.push(self.expr(e)),
                        CallArg::Binder(_) => return CExpr::Lit(Val::Err),
                    }
                }
                let ps: Vec<DefId> = params.iter().map(|p| p.id).collect();
                self.nested(|c| c.with_params(&ps, xs, |c| c.expr(body)))
            }
            _ => CExpr::Lit(Val::Err),
        }
    }

    /// A generator and its argument; instead, `Err` or what is unsupported.
    fn generator(&mut self, e: &'static IrExpr) -> Result<(CExpr, Gen), CExpr> {
        let ExprKind::Call(gp, gargs) = e.kind else {
            return Err(CExpr::Lit(Val::Err));
        };
        let Res::Builtin(gsym) = gp.res else {
            return Err(CExpr::Lit(Val::Err));
        };
        let gname = self.name(gsym);
        Ok(if gname == "cut_positions" {
            let (rule, _) = self.rule.expect("costs are compiled per rule");
            if matches!(rule.find(), Find::None) {
                return Err(CExpr::Lit(Val::Err));
            }
            let ops: Option<Vec<_>> = gargs
                .iter()
                .map(|a| match a {
                    CallArg::Expr(e) => match self.expr(e).as_lit() {
                        Some(Val::Op(o)) => Some(o),
                        _ => None,
                    },
                    _ => None,
                })
                .collect();
            let Some(c) = ops.as_deref().and_then(CutConns::from_ops) else {
                return Err(CExpr::Unsupported(
                    "`cut_positions` of non-constant connectives".into(),
                ));
            };
            // The generator reads the find formula, not an argument.
            (CExpr::Lit(Val::Bool(true)), Gen::CutPositions(c))
        } else if gname == "left_spine" || gname == "operands" {
            let [CallArg::Expr(t), CallArg::Expr(o)] = gargs else {
                return Err(CExpr::Lit(Val::Err));
            };
            let garg = self.expr(t);
            match self.expr(o).as_lit() {
                Some(Val::Op(op)) if gname == "left_spine" => (garg, Gen::LeftSpine(op)),
                Some(Val::Op(op)) => (garg, Gen::Operands(op)),
                Some(_) => return Err(CExpr::Lit(Val::Err)),
                None => {
                    return Err(CExpr::Unsupported(format!(
                        "`{gname}` of a non-constant operator"
                    )));
                }
            }
        } else {
            let garg = match gargs {
                [CallArg::Expr(e)] => self.expr(e),
                // the generators of the sequent's formulas take no argument
                [] => CExpr::Lit(Val::Bool(true)),
                _ => return Err(CExpr::Lit(Val::Err)),
            };
            let generator = match gname {
                "sequent_formulas" => Gen::SequentFormulas,
                "antec_formulas" => Gen::AntecFormulas,
                "succ_formulas" => Gen::SuccFormulas,
                "sub_terms" => Gen::SubTerms,
                "super_terms" if matches!(garg, CExpr::Call(B::Find, _)) => Gen::SuperTerms,
                "super_terms" => {
                    return Err(CExpr::Unsupported(
                        "`super_terms` of a term other than `find`".into(),
                    ));
                }
                n => return Err(CExpr::Unsupported(format!("`{n}`"))),
            };
            (garg, generator)
        })
    }

    /// `sum(x in gen: body)`, `any(..)`, `all(..)`.
    fn binder(&mut self, name: &str, bd: &'static ir::Binder<'static>) -> CExpr {
        let kind = match name {
            "sum" => Fold::Sum,
            "any" => Fold::Any,
            "all" => Fold::All,
            _ => return CExpr::Lit(Val::Err),
        };
        let (garg, generator) = match self.generator(bd.generator) {
            Ok(g) => g,
            Err(e) => return e,
        };
        let slot = self.slot();
        let body = self.with_params(&[bd.def], vec![CExpr::Local(slot)], |c| c.expr(bd.body));
        if let Some(Val::Err) = garg.as_lit() {
            return CExpr::Lit(Val::Err);
        }
        CExpr::Fold {
            kind,
            slot,
            generator,
            arg: Box::new(garg),
            body: Box::new(body),
        }
    }

    /// A builtin of the current rule, folded where the rule determines it.
    fn builtin(&mut self, name: &str, args: Vec<CExpr>) -> CExpr {
        let (rule, _) = self.rule.expect("costs are compiled per rule");
        let find = rule.find();
        let lit = CExpr::Lit;
        let seq_find = matches!(find, Find::Sequent { .. });
        let no_find = matches!(find, Find::None);
        if args.iter().any(|a| a.as_lit() == Some(Val::Err)) && name != "is_instantiated" {
            return lit(Val::Err);
        }
        let call = |b: B, args: Vec<CExpr>| {
            if no_find
                && matches!(
                    b,
                    B::Find
                        | B::FindFormula
                        | B::FindDepth
                        | B::FindAtTop
                        | B::FindInAntec
                        | B::DirectlyBelow
                        | B::FindRightish
                        | B::SubsumedModulus
                        | B::NotBelowQuantifier
                        | B::BelowBinder
                        | B::CountMaxDPath
                        | B::CountPosDPath
                        | B::PurePosDPath
                        | B::AllowedCutPosition
                )
            {
                lit(Val::Err)
            } else {
                CExpr::Call(b, args.into_boxed_slice())
            }
        };
        match name {
            "matched_assumes" => lit(Val::Bool(true)),
            "branch_count" => lit(Val::Int(rule.goals().len() as i64)),
            "different_assumes_and_find" if rule.assumes().is_empty() || no_find => {
                lit(Val::Bool(true))
            }
            "different_assumes_and_find" => call(B::DiffAssumes, args),
            "different_replacewith_and_find" => {
                let rewrites = rule
                    .goals()
                    .iter()
                    .any(|g| matches!(g.replace, Replace::Term(_)));
                if rewrites && matches!(find, Find::Term(_)) {
                    call(B::DiffReplacewith, args)
                } else {
                    lit(Val::Bool(true))
                }
            }
            "find" => call(B::Find, args),
            "find_formula" => call(B::FindFormula, args),
            "assumes" => call(B::Assumes, args),
            "sub" => call(B::Sub, args),
            "inst" => match args.first() {
                Some(a) if trivial(a) && !matches!(a, CExpr::Local(_)) => a.clone(),
                _ => call(B::Inst, args),
            },
            "is_instantiated" => match args.first() {
                Some(CExpr::Sv(sv)) if !rule.is_free(*sv) => lit(Val::Bool(true)),
                _ => call(B::IsInstantiated, args),
            },
            "find_depth" if seq_find => lit(Val::Int(0)),
            "find_depth" => call(B::FindDepth, args),
            "find_at_top_level" if seq_find => lit(Val::Bool(true)),
            "find_at_top_level" => call(B::FindAtTop, args),
            "find_in_antec" => match find {
                Find::Sequent {
                    ante: Some(_),
                    succ: None,
                } => lit(Val::Bool(true)),
                Find::Sequent {
                    ante: None,
                    succ: Some(_),
                } => lit(Val::Bool(false)),
                _ => call(B::FindInAntec, args),
            },
            "directly_below_op_at_idx" if seq_find => lit(Val::Bool(false)),
            "directly_below_op_at_idx" => call(B::DirectlyBelow, args),
            "find_rightish" if seq_find => lit(Val::Int(0)),
            "find_rightish" => call(B::FindRightish, args),
            "subsumed_modulus" if seq_find => lit(Val::Bool(false)),
            "subsumed_modulus" => call(B::SubsumedModulus, args),
            "not_below_quantifier" if seq_find => lit(Val::Bool(true)),
            "not_below_quantifier" => call(B::NotBelowQuantifier, args),
            "below_binder" if seq_find => lit(Val::Bool(false)),
            "below_binder" => call(B::BelowBinder, args),
            "count_max_d_path" => call(B::CountMaxDPath, args),
            "count_pos_d_path" => call(B::CountPosDPath, args),
            "pure_pos_d_path" => call(B::PurePosDPath, args),
            "count_occurrences" => call(B::CountOccurrences, args),
            "predict_instance" => call(B::PredictInstance, args),
            "polarity_occurrences" => call(B::PolarityOccurrences, args),
            "allowed_cut_position" if seq_find => lit(Val::Bool(true)),
            "allowed_cut_position" => call(B::AllowedCutPosition, args),
            "contains" => call(B::Contains, args),
            "eq" => call(B::Eq, args),
            "is_atom" => call(B::IsAtom, args),
            "is_literal" => call(B::IsLiteral, args),
            "has_op" => call(B::HasOp, args),
            "contains_op" => call(B::ContainsOp, args),
            "term_smaller_than" => call(B::TermSmaller, args),
            "literals_smaller_than" | "int_literals_smaller_than" => call(B::LiteralsSmaller, args),
            "clauses_smaller_than" | "int_clauses_smaller_than" => call(B::ClausesSmaller, args),
            "matrix" => call(B::Matrix, args),
            "binder_prefix" => call(B::BinderPrefix, args),
            "is_int" => call(B::IntShape(IntShape::Int), args),
            "is_polynomial" => call(B::IntShape(IntShape::Polynomial), args),
            "is_monomial" => call(B::IntShape(IntShape::Monomial), args),
            "is_int_atom" => call(B::IntShape(IntShape::Atom), args),
            "contains_product" => call(B::IntShape(IntShape::ContainsProduct), args),
            "is_int_literal" => call(B::IntShape(IntShape::Literal), args),
            "is_neg_literal" => call(B::IntShape(IntShape::NegLiteral), args),
            "is_zero_literal" => call(B::IntShape(IntShape::Zero), args),
            "is_one_literal" => call(B::IntShape(IntShape::One), args),
            "monomials_smaller_than" => call(B::MonomialsSmaller, args),
            "atoms_smaller_than" => call(B::AtomsSmaller, args),
            "monomial_reducible" => call(B::MonomialReducible, args),
            "coeff_gcd" | "divide_poly_down" | "divide_poly_up" | "monomial_column_op"
            | "reduce_monomials" | "poly_div_coeff" => {
                CExpr::Unsupported(format!("`{name}` outside of `instantiate t = ...`"))
            }
            "monomials_coprime" => call(B::MonomialsCoprime, args),
            "product_within" => call(B::ProductWithin { exactly: false }, args),
            "is_root" => call(B::IsRoot, args),
            "product_is" => call(B::ProductWithin { exactly: true }, args),
            "ruleset_applications" => CExpr::Call(
                B::Applications,
                self.set_rules
                    .iter()
                    .map(|&r| lit(Val::Int(r as i64)))
                    .collect(),
            ),
            "poly_lt" | "poly_leq" | "poly_eq" if !matches!(args.len(), 2 | 4 | 5) => {
                CExpr::Unsupported(format!("`{name}` with {} arguments", args.len()))
            }
            "poly_lt" => call(B::Poly(PolyCmp::Lt), args),
            "poly_leq" => call(B::Poly(PolyCmp::Leq), args),
            "poly_eq" => call(B::Poly(PolyCmp::Eq), args),
            "eliminable_quantifier" => call(B::EliminableQuantifier, args),
            "splittable_quantified" => call(B::SplittableQuantified, args),
            "scale" | "min" | "max" | "abs" => {
                let b = match name {
                    "scale" => B::Scale,
                    "min" => B::Min,
                    "max" => B::Max,
                    _ => B::Abs,
                };
                let lits: Option<Vec<Val>> = args.iter().map(|a| a.as_lit()).collect();
                match lits {
                    Some(vs) => lit(eval::cost_fn(b, &vs)),
                    None => call(b, args),
                }
            }
            n => CExpr::Unsupported(format!("`{n}`")),
        }
    }
}

#[cfg(test)]
#[path = "compiled_tests.rs"]
mod tests;
