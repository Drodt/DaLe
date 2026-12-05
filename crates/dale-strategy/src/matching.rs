//! Matching triggers against the terms of a goal (step 4 of the gamma plan), after KeY's
//! `BasicMatching` (`key.core/.../strategy/quantifierHeuristics/BasicMatching.java`).
//!
//! A trigger ([`UniTrigger`](crate::triggers::UniTrigger)) is a term of the matrix of a quantified formula in which the
//! variables of the prefix are loose bound variables. Matching it against a closed term of the
//! goal binds them to closed terms; each step instantiates only the first (outermost) variable,
//! so only its binding is kept. Matching is syntactic: a trigger matches a term that has its
//! shape, with the same closed term wherever the same variable occurs.
//!
//! The candidates are the closed subterms of the goal's formulas, below binders too (as KeY's
//! `TermsCollector`), but not the formulas themselves.
//!
//! [`InstCache`] keeps, per worker, the triggers of each quantified formula and, for each trigger
//! and formula, the terms matching yields: both depend on the terms alone, so they are computed
//! once however many goals the formulas occur in.
//!
//! TODO: matching modulo the equations of the goal (an E-graph, as in SMT solvers) would replace
//! [`matches_in`]; it changes which instances are found, not their soundness.

use std::sync::Arc;

use dale_logic::{TermIdx, TermPool};

use crate::hash::{FxMap, FxSet};
use crate::triggers::{self, TriggerOps, TriggerSet};

/// What the instantiation phase keeps between goals: one per worker, for the terms of its pool.
/// Only a speed-up: everything in it is a function of the terms.
#[derive(Default)]
pub struct InstCache {
    /// The triggers of each formula ([`triggers::select`]); `None` if it has none.
    triggers: FxMap<TermIdx, Option<Arc<TriggerSet>>>,
    /// `(trigger, variable, formula)`: what matching the trigger in the formula binds the variable
    /// to, in the order found, without repetitions.
    matches: FxMap<(TermIdx, u32, TermIdx), Arc<[TermIdx]>>,
}

impl InstCache {
    /// Forgets everything: for a worker that switches to a pool in which the same indices may
    /// denote other terms.
    pub(crate) fn forget_terms(&mut self) {
        self.triggers.clear();
        self.matches.clear();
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
        pool: &TermPool,
        trigger: TermIdx,
        var: u32,
        formula: TermIdx,
    ) -> Arc<[TermIdx]> {
        self.matches
            .entry((trigger, var, formula))
            .or_insert_with(|| {
                let mut out = Vec::new();
                matches_in(pool, trigger, var, formula, &mut out);
                out.into()
            })
            .clone()
    }
}

/// Pushes to `out` what matching `trigger` against each closed proper subterm of `formula` binds
/// the variable with index `var` to, in the order of a pre-order walk, each term once.
pub fn matches_in(
    pool: &TermPool,
    trigger: TermIdx,
    var: u32,
    formula: TermIdx,
    out: &mut Vec<TermIdx>,
) {
    let mut seen = FxSet::default();
    let mut found = FxSet::default();
    let mut stack: Vec<TermIdx> = pool.subs_of(formula).iter().rev().copied().collect();
    let mut binding: Vec<(u32, TermIdx)> = Vec::new();
    while let Some(t) = stack.pop() {
        if !seen.insert(t) {
            continue;
        }
        if pool[t].is_closed() {
            binding.clear();
            if match_at(pool, trigger, t, 0, &mut binding)
                && let Some(&(_, b)) = binding.iter().find(|(v, _)| *v == var)
                && found.insert(b)
            {
                out.push(b);
            }
        }
        stack.extend(pool.subs_of(t).iter().rev());
    }
}

/// Whether `pat` (at `depth` binders below the trigger's context) matches `t`, extending
/// `binding` (variable index in the trigger's context, closed term).
fn match_at(
    pool: &TermPool,
    pat: TermIdx,
    t: TermIdx,
    depth: u32,
    binding: &mut Vec<(u32, TermIdx)>,
) -> bool {
    if pat == t {
        return true;
    }
    let p = &pool[pat];
    // a pattern without variables of the context matches itself only
    if p.loose() <= depth {
        return false;
    }
    let pop = &pool[p.op()];
    if let Some(k) = pop.var_index() {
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
    if p.op() != pool.op_of(t) {
        return false;
    }
    let (ps, ts) = (pool.subs_of(pat), pool.subs_of(t));
    let mark = binding.len();
    for (i, (&a, &b)) in ps.iter().zip(ts).enumerate() {
        let d = depth + u32::from(pop.binds(i));
        if !match_at(pool, a, b, d, binding) {
            binding.truncate(mark);
            return false;
        }
    }
    true
}
