//! Matching triggers against the terms of a goal (step 4 of the gamma plan), after KeY's
//! `BasicMatching` (`key.core/.../strategy/quantifierHeuristics/BasicMatching.java`).
//!
//! A trigger ([`UniTrigger`](crate::triggers::UniTrigger)) is a term of the matrix of a quantified formula in which the
//! variables of the prefix are loose bound variables. Matching it against a closed term of the
//! goal binds them to closed terms; each step instantiates only the first (outermost) variable,
//! so only its binding is kept. Matching is syntactic: a trigger matches a term that has its
//! shape, with the same closed term wherever the same variable occurs.
//!
//! The candidates are the closed subterms of the goal's formulas, the formulas themselves and
//! subterms below binders included, so that a trigger `q(x)` matches the atom `q(c)`.
//!
//! The subterms that are not closed, those with variables bound by a quantifier of their formula,
//! are matched *two-sidedly* (KeY's `TwoSidedMatching`): their variables are bound too, to closed
//! terms of the trigger. The trigger `p(sk2, y)` of `\forall y. p(sk2, y)` thus finds `y := sk1`
//! in `\forall x. not p(x, sk1)` (with `x := sk2`), an instance no closed term of the goal
//! suggests. The two terms are unified, so variables of both sides may be bound to each other
//! (`m(x, x)` and `m(y, sk)` give `x := sk`), but only a closed binding of the variable to
//! instantiate counts (KeY keeps only ground substitutions too).
//!
//! A trigger with existential variables of the prefix
//! ([`UniTrigger::needs_unify`](crate::triggers::UniTrigger::needs_unify), as `hates(x, y)` of
//! `\forall x. \exists y. not hates(x, y)`) is only matched two-sidedly, its existential variables
//! unified like the others: against a closed term it yields nothing, as in KeY (`NEEDS_UNIFY`
//! in `UniTrigger.computeSubstitutionsForTerm`), since `y` stands for a witness that no closed
//! term of the goal names.
//!
//! [`InstCache`] keeps, per worker, the triggers of each quantified formula and, for each trigger
//! and formula, the terms matching yields: both depend on the terms alone, so they are computed
//! once however many goals the formulas occur in.
//!
//! Where an arithmetic subterm of a trigger (`\arithmetic`) below its top does not match (as the
//! index in `f(i + 1)` against `f(c)`), it is solved for its variable if it is affine in one (KeY's `IntegerTheorySupport.solveForVariable`): `i + 1`
//! against `c` binds `i` to `c - 1`, written as a polynomial (`c + -1`). Any instance of a
//! universal formula is sound, so a solution that does not reproduce the term only costs an
//! instance.
//!
//! TODO: KeY adds a surcharge (10000) to instances found only by solving (their origin, see the
//! TODO on origins in the crate docs); here they cost what the prediction says.
//! TODO: matching modulo the equations of the goal (an E-graph, as in SMT solvers) would replace
//! [`matches_in`]; it changes which instances are found, not their soundness.

use std::sync::Arc;

use dale_logic::{TermIdx, TermPool};

use crate::arith::ArithOps;
use crate::hash::{FxMap, FxSet};
use crate::triggers::{self, Trigger, TriggerOps, TriggerSet};

/// What the instantiation phase keeps between goals: one per worker, for the terms of its pool.
/// Only a speed-up: everything in it is a function of the terms.
#[derive(Default)]
pub struct InstCache {
    /// The triggers of each formula ([`triggers::select`]); `None` if it has none.
    triggers: FxMap<TermIdx, Option<Arc<TriggerSet>>>,
    /// `(trigger, variable, formula, unify only)`: what matching the trigger in the formula binds the variable
    /// to, in the order found, without repetitions.
    matches: FxMap<(TermIdx, u32, TermIdx, bool), Arc<[TermIdx]>>,
    /// `(trigger, formula, unify only)`: every binding of the trigger's variables that matching
    /// it in the formula yields ([`Binding`]), in the order found, without repetitions.
    bindings: FxMap<(TermIdx, TermIdx, bool), Arc<[Binding]>>,
    /// The polarities of formulas, for the tie-break of instances (`polarity_occurrences`).
    pub(crate) polarities: std::cell::RefCell<crate::eval::Polarities>,
    /// The assumed literals of the goal last asked about, for predicting instances.
    pub(crate) assumed: std::cell::RefCell<crate::predict::Assumed>,
    /// `(quantified formula, formula)`: the matches of the quantified formula's triggers in the
    /// formula ([`InstCache::trigger_matches`]).
    trigger_matches: FxMap<(TermIdx, TermIdx), TriggerMatches>,
}

/// The matches of the triggers of a quantified formula in another formula: for each trigger term
/// that has some ([`trigger_terms`], by its index there), all its [`Binding`]s, in that order.
type TriggerMatches = Box<[(u32, Arc<[Binding]>)]>;

/// The terms of the triggers of `set`, in order: each uni-trigger's (if it binds the first
/// variable), each element of a multi-trigger; with whether they only unify.
pub fn trigger_terms(set: &TriggerSet) -> impl Iterator<Item = Option<(TermIdx, bool)>> + '_ {
    let first = set.first_var();
    set.triggers
        .iter()
        .flat_map(move |tr| -> Box<dyn Iterator<Item = _>> {
            match tr {
                Trigger::Uni(u) => Box::new(std::iter::once(
                    (u.vars & first != 0).then_some((u.term, u.needs_unify)),
                )),
                Trigger::Multi { elements, .. } => {
                    Box::new(elements.iter().map(|e| Some((e.term, e.needs_unify))))
                }
            }
        })
}

impl InstCache {
    /// Forgets everything: for a worker that switches to a pool in which the same indices may
    /// denote other terms.
    pub(crate) fn forget_terms(&mut self) {
        self.triggers.clear();
        self.matches.clear();
        self.bindings.clear();
        self.polarities.get_mut().clear();
        self.assumed.get_mut().clear();
        self.trigger_matches.clear();
    }

    /// Makes sure the matches of the triggers of the quantified formula `src` (whose triggers are
    /// `set`) in `formula` are kept ([`InstCache::trigger_matches`]).
    pub(crate) fn find_trigger_matches(
        &mut self,
        pool: &mut TermPool,
        ops: &TriggerOps,
        src: TermIdx,
        set: &TriggerSet,
        formula: TermIdx,
    ) {
        if self.trigger_matches.contains_key(&(src, formula)) {
            return;
        }
        let mut out = Vec::new();
        for (j, t) in trigger_terms(set).enumerate() {
            if let Some((term, unify)) = t {
                let l = self.bindings_ref(pool, ops, term, formula, unify);
                if !l.is_empty() {
                    out.push((j as u32, l.clone()));
                }
            }
        }
        self.trigger_matches.insert((src, formula), out.into());
    }

    /// The matches of the triggers of the quantified formula `src` in `formula`, once
    /// [`find_trigger_matches`](Self::find_trigger_matches) found them; see [`TriggerMatches`].
    /// Kept for the pair: they depend on nothing else.
    pub(crate) fn trigger_matches(
        &self,
        src: TermIdx,
        formula: TermIdx,
    ) -> &[(u32, Arc<[Binding]>)] {
        self.trigger_matches
            .get(&(src, formula))
            .map_or(&[], |m| &m[..])
    }

    /// The triggers of `formula`.
    pub fn triggers(
        &mut self,
        pool: &mut TermPool,
        ops: &TriggerOps,
        formula: TermIdx,
    ) -> Option<Arc<TriggerSet>> {
        if let Some(s) = self.triggers.get(&formula) {
            return s.clone();
        }
        let s = triggers::select(pool, ops, formula).map(Arc::new);
        self.triggers.insert(formula, s.clone());
        s
    }

    /// The terms that matching `trigger` against the closed subterms of `formula` binds the
    /// variable with index `var` (in the context of the trigger) to: see [`matches_in`].
    pub fn matches(
        &mut self,
        pool: &mut TermPool,
        ops: &TriggerOps,
        trigger: TermIdx,
        var: u32,
        formula: TermIdx,
    ) -> Arc<[TermIdx]> {
        self.matches_ref(pool, ops, trigger, var, formula, false)
            .clone()
    }

    /// [`matches`](Self::matches), borrowed: no reference count to change. With `unify_only`
    /// (a trigger with existential variables), only the two-sided matches.
    pub(crate) fn matches_ref(
        &mut self,
        pool: &mut TermPool,
        ops: &TriggerOps,
        trigger: TermIdx,
        var: u32,
        formula: TermIdx,
        unify_only: bool,
    ) -> &Arc<[TermIdx]> {
        self.matches
            .entry((trigger, var, formula, unify_only))
            .or_insert_with(|| {
                let mut out = Vec::new();
                collect_matches(pool, ops, trigger, var, formula, unify_only, &mut out);
                out.into()
            })
    }
}

/// A match of a trigger: its variables (indices in the context of the trigger) bound to closed
/// terms, sorted by variable. A two-sided match may leave some unbound.
pub type Binding = Arc<[(u32, TermIdx)]>;

impl InstCache {
    /// The bindings of all the trigger's variables that matching it in `formula` yields, as
    /// [`matches`](Self::matches) yields those of one variable: the closed subterms matched, the
    /// others unified ([`match_two_sided`]); with `unify_only`, only the latter.
    pub(crate) fn bindings_ref(
        &mut self,
        pool: &mut TermPool,
        ops: &TriggerOps,
        trigger: TermIdx,
        formula: TermIdx,
        unify_only: bool,
    ) -> &Arc<[Binding]> {
        self.bindings
            .entry((trigger, formula, unify_only))
            .or_insert_with(|| {
                let mut out = Vec::new();
                collect_bindings(pool, ops, trigger, formula, unify_only, &mut out);
                out.into()
            })
    }
}

/// See [`InstCache::bindings_ref`].
fn collect_bindings(
    pool: &mut TermPool,
    ops: &TriggerOps,
    trigger: TermIdx,
    formula: TermIdx,
    unify_only: bool,
    out: &mut Vec<Binding>,
) {
    let mut seen = FxSet::default();
    let mut found: FxSet<Binding> = FxSet::default();
    let mut stack: Vec<TermIdx> = vec![formula];
    let mut binding: Vec<(u32, TermIdx)> = Vec::new();
    while let Some(t) = stack.pop() {
        if !seen.insert(t) {
            continue;
        }
        let b = if pool[t].is_closed() {
            binding.clear();
            (!unify_only && match_at(pool, &ops.arith, trigger, t, 0, false, &mut binding))
                .then(|| binding.clone())
        } else if pool.op_of(t) == pool.op_of(trigger) {
            unify_closed(pool, trigger, t)
        } else {
            None
        };
        if let Some(mut b) = b.filter(|b| !b.is_empty()) {
            b.sort_unstable_by_key(|&(v, _)| v);
            let b: Binding = b.into();
            if found.insert(b.clone()) {
                out.push(b);
            }
        }
        let subs: Vec<TermIdx> = pool.subs_of(t).iter().rev().copied().collect();
        stack.extend(subs);
    }
}

/// Pushes to `out` what matching `trigger` against each closed subterm of `formula` binds
/// the variable with index `var` to, in the order of a pre-order walk, each term once.
pub fn matches_in(
    pool: &mut TermPool,
    ops: &TriggerOps,
    trigger: TermIdx,
    var: u32,
    formula: TermIdx,
    out: &mut Vec<TermIdx>,
) {
    collect_matches(pool, ops, trigger, var, formula, false, out)
}

/// [`matches_in`], or with `unify_only` only its two-sided matches.
fn collect_matches(
    pool: &mut TermPool,
    ops: &TriggerOps,
    trigger: TermIdx,
    var: u32,
    formula: TermIdx,
    unify_only: bool,
    out: &mut Vec<TermIdx>,
) {
    let mut seen = FxSet::default();
    let mut found = FxSet::default();
    let mut stack: Vec<TermIdx> = vec![formula];
    let mut binding: Vec<(u32, TermIdx)> = Vec::new();
    while let Some(t) = stack.pop() {
        if !seen.insert(t) {
            continue;
        }
        if pool[t].is_closed() {
            binding.clear();
            if !unify_only
                && match_at(pool, &ops.arith, trigger, t, 0, false, &mut binding)
                && let Some(&(_, b)) = binding.iter().find(|(v, _)| *v == var)
                && found.insert(b)
            {
                out.push(b);
            }
        } else if pool.op_of(t) == pool.op_of(trigger)
            && let Some(b) = match_two_sided(pool, trigger, t, var)
            && found.insert(b)
        {
            out.push(b);
        }
        let subs: Vec<TermIdx> = pool.subs_of(t).iter().rev().copied().collect();
        stack.extend(subs);
    }
}

/// Whether `pat` (at `depth` binders below the trigger's context) matches `t`, extending
/// `binding` (variable index in the trigger's context, closed term). Where an arithmetic term of
/// the pattern below the top (`nested`) does not match, it is solved for its variable
/// ([`ArithOps::solve`]); at the top, solving would match every term of the sort.
fn match_at(
    pool: &mut TermPool,
    arith: &ArithOps,
    pat: TermIdx,
    t: TermIdx,
    depth: u32,
    nested: bool,
    binding: &mut Vec<(u32, TermIdx)>,
) -> bool {
    if pat == t {
        return true;
    }
    let (loose, op) = (pool[pat].loose(), pool[pat].op());
    // a pattern without variables of the context matches itself only
    if loose <= depth {
        return false;
    }
    if let Some(k) = pool[op].var_index() {
        // a variable of the context (one bound inside the pattern was ruled out above)
        let v = (k - depth as u64) as u32;
        // (whether the term fits the variable's sort is checked when it is bound to the schema
        // variable)
        if !pool[t].is_closed() {
            return false;
        }
        return match binding.iter().find(|(w, _)| *w == v) {
            Some(&(_, b)) => b == t,
            None => {
                binding.push((v, t));
                true
            }
        };
    }
    if op == pool.op_of(t) {
        let ps: Vec<TermIdx> = pool.subs_of(pat).to_vec();
        let ts: Vec<TermIdx> = pool.subs_of(t).to_vec();
        let mark = binding.len();
        let mut ok = true;
        for (i, (&a, &b)) in ps.iter().zip(&ts).enumerate() {
            let d = depth + u32::from(pool[op].binds(i));
            if !match_at(pool, arith, a, b, d, true, binding) {
                binding.truncate(mark);
                ok = false;
                break;
            }
        }
        if ok {
            return true;
        }
    }
    nested && solve(pool, arith, pat, t, depth, binding)
}

/// The two sides of a two-sided match: the trigger and the term of the other formula.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Side2 {
    Trigger,
    Other,
}

/// A term of one side, at `depth` binders below that side's context.
type Side2Term = (Side2, TermIdx, u32);

/// Unifies the trigger `pat` with `t`, a term of another formula whose loose variables are that
/// formula's: the two-sided match of the module documentation. Returns the closed term the
/// trigger variable `var` is bound to, if the terms unify and it is bound to one.
fn match_two_sided(pool: &TermPool, pat: TermIdx, t: TermIdx, var: u32) -> Option<TermIdx> {
    let b = unify_closed(pool, pat, t)?;
    b.iter().find(|(v, _)| *v == var).map(|&(_, x)| x)
}

/// Unifies the trigger `pat` with `t` as [`match_two_sided`] does, and returns the trigger's
/// variables that end up bound to closed terms (followed through variables bound to variables).
fn unify_closed(pool: &TermPool, pat: TermIdx, t: TermIdx) -> Option<Vec<(u32, TermIdx)>> {
    let mut subst: Vec<((Side2, u32), Side2Term)> = Vec::new();
    if !unify(
        pool,
        (Side2::Trigger, pat, 0),
        (Side2::Other, t, 0),
        &mut subst,
    ) {
        return None;
    }
    let mut out = Vec::new();
    for &((side, v), b) in &subst {
        if side == Side2::Trigger && !out.iter().any(|&(w, _)| w == v) {
            let x = deref(pool, b, &subst);
            if pool[x.1].is_closed() {
                out.push((v, x.1));
            }
        }
    }
    Some(out)
}

/// The variable of its side that `x` is, if it is one.
fn side_var(pool: &TermPool, (side, t, depth): Side2Term) -> Option<(Side2, u32)> {
    let k = pool[pool.op_of(t)].var_index()?;
    (k >= depth as u64).then(|| (side, (k - depth as u64) as u32))
}

/// `x` with its variable replaced by what it is bound to, as long as it is a bound variable.
fn deref(pool: &TermPool, mut x: Side2Term, subst: &[((Side2, u32), Side2Term)]) -> Side2Term {
    for _ in 0..=subst.len() {
        match side_var(pool, x).and_then(|v| subst.iter().find(|(k, _)| *k == v)) {
            Some(&(_, b)) => x = b,
            None => break,
        }
    }
    x
}

/// Syntactic unification of two terms of the two sides. A variable is only bound to a term that
/// stands on its own: closed, or at the top of its side (no binder of its side above it).
fn unify(
    pool: &TermPool,
    a: Side2Term,
    b: Side2Term,
    subst: &mut Vec<((Side2, u32), Side2Term)>,
) -> bool {
    let (a, b) = (deref(pool, a, subst), deref(pool, b, subst));
    let free = |x: Side2Term| pool[x.1].loose() > x.2;
    if !free(a) && !free(b) {
        // neither has variables of its side
        return a.1 == b.1;
    }
    let movable = |x: Side2Term| x.2 == 0 || pool[x.1].is_closed();
    match (side_var(pool, a), side_var(pool, b)) {
        (Some(v), Some(w)) if v == w => return true,
        (Some(v), _) => {
            if !movable(b) {
                return false;
            }
            subst.push((v, b));
            return true;
        }
        (None, Some(w)) => {
            if !movable(a) {
                return false;
            }
            subst.push((w, a));
            return true;
        }
        (None, None) => {}
    }
    let op = pool.op_of(a.1);
    if op != pool.op_of(b.1) {
        return false;
    }
    let mark = subst.len();
    for (i, (&x, &y)) in pool.subs_of(a.1).iter().zip(pool.subs_of(b.1)).enumerate() {
        let inner = u32::from(pool[op].binds(i));
        if !unify(pool, (a.0, x, a.2 + inner), (b.0, y, b.2 + inner), subst) {
            subst.truncate(mark);
            return false;
        }
    }
    true
}

/// Solves the arithmetic pattern `pat` against `t` for its one unbound variable, if `t` is a
/// closed term of the same sort.
fn solve(
    pool: &mut TermPool,
    arith: &ArithOps,
    pat: TermIdx,
    t: TermIdx,
    depth: u32,
    binding: &mut Vec<(u32, TermIdx)>,
) -> bool {
    if !arith.is_arithmetic(pool, pat)
        || !pool[t].is_closed()
        || pool.sort_of(t) != pool.sort_of(pat)
    {
        return false;
    }
    // an atom of the pattern: closed (`None`), an unbound variable of the context, or something
    // the solver does not handle
    let var = |pool: &TermPool, a: TermIdx| -> Option<Result<u32, ()>> {
        if pool[a].is_closed() {
            return None;
        }
        Some(match pool[pool.op_of(a)].var_index() {
            Some(k) if k >= depth as u64 => {
                let v = (k - depth as u64) as u32;
                if binding.iter().any(|(w, _)| *w == v) {
                    Err(())
                } else {
                    Ok(v)
                }
            }
            _ => Err(()),
        })
    };
    match arith.solve(pool, pat, t, &var) {
        Some((v, sol)) => {
            binding.push((v, sol));
            true
        }
        None => false,
    }
}
