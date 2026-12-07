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
    /// The polarities of formulas, for the tie-break of instances (`polarity_occurrences`).
    pub(crate) polarities: std::cell::RefCell<crate::eval::Polarities>,
    /// The assumed literals of the goal last asked about, for predicting instances.
    pub(crate) assumed: std::cell::RefCell<crate::predict::Assumed>,
}

impl InstCache {
    /// Forgets everything: for a worker that switches to a pool in which the same indices may
    /// denote other terms.
    pub(crate) fn forget_terms(&mut self) {
        self.triggers.clear();
        self.matches.clear();
        self.polarities.get_mut().clear();
        self.assumed.get_mut().clear();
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
        self.matches_ref(pool, ops, trigger, var, formula).clone()
    }

    /// [`matches`](Self::matches), borrowed: no reference count to change.
    pub(crate) fn matches_ref(
        &mut self,
        pool: &mut TermPool,
        ops: &TriggerOps,
        trigger: TermIdx,
        var: u32,
        formula: TermIdx,
    ) -> &Arc<[TermIdx]> {
        self.matches
            .entry((trigger, var, formula))
            .or_insert_with(|| {
                let mut out = Vec::new();
                matches_in(pool, ops, trigger, var, formula, &mut out);
                out.into()
            })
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
            if match_at(pool, &ops.arith, trigger, t, 0, false, &mut binding)
                && let Some(&(_, b)) = binding.iter().find(|(v, _)| *v == var)
                && found.insert(b)
            {
                out.push(b);
            }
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
