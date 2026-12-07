//! Predicting the cost of an instance of a quantified formula (step 5 of the gamma plan), after
//! KeY's `PredictCostProver` (`key.core/.../strategy/quantifierHeuristics/PredictCostProver.java`).
//!
//! The matrix of `all x. ... phi` with `x := t` is read as a conjunction of clauses
//! (`\conjunction`) of literals (`\disjunction`, `\negation`), and each clause is refined against
//! the literals the goal assumes: the formulas of the antecedent and the negated formulas of the
//! succedent that are not quantified. A literal that an assumed literal proves makes its clause
//! true (it is dropped), one it refutes is dropped from its clause; a clause refined to a single
//! literal is assumed for the clauses after it. The prediction is
//!
//! * `0` if a clause is refuted entirely: the instance closes the goal;
//! * `-1` if every clause is proved and none was a unit: the instance is useless;
//! * otherwise the product of the sizes of the clauses that are left (`1`: only units, which the
//!   instance adds as new facts; `n > 1`: it splits).
//!
//! Literals are decided syntactically: `\truth` and `\falsity` decide themselves, an `\equality`
//! with equal sides holds (KeY's `EqualityTheorySupport.decideStrippedSelf`), and a literal
//! equal to an assumed one up to negations is proved or refuted by it (KeY's
//! `EqualityTheorySupport.decideFromAxiom`). The matrix is not instantiated in the pool: its
//! literals are compared with `x` read as `t` (only the first variable of the prefix is
//! instantiated, as in KeY; literals with the other variables are never decided).
//!
//! Integer comparisons (and equations of integers) are decided by the `arith` module, on their
//! own (`1 <= 2`, `t < t + 1`) and from an assumed comparison (`t <= c` from `t <= c - 1`), as
//! KeY's `IntegerTheorySupport` does with `HandleArith`.
//!
//! TODO: KeY normalises the literals modulo the goal's equations (its `Congruence`); here they
//! are compared syntactically.

use dale_logic::{Sequent, Side, TermIdx, TermPool};

use crate::arith::Atom;
use crate::triggers::{
    self, CONJUNCTION, DISJUNCTION, EQUALITY, EXISTENTIAL, FALSITY, NEGATION, TRUTH, TriggerOps,
    UNIVERSAL,
};

/// A literal without its negations: a term of the goal, or of the matrix (`pat`).
#[derive(Clone, Copy, Debug)]
struct Lit {
    atom: TermIdx,
    neg: bool,
    pat: bool,
}

/// The prediction for `formula` (which must start with a universal quantifier) instantiated with
/// `t`, in the goal `seq`; see the module docs. `None` if `formula` is not universal.
pub(crate) fn predict(
    pool: &TermPool,
    ops: &TriggerOps,
    seq: &Sequent,
    formula: TermIdx,
    t: TermIdx,
) -> Option<i64> {
    if !ops.has(pool, formula, UNIVERSAL) {
        return None;
    }
    let mut prefix = 0u32;
    let mut matrix = formula;
    while ops.has(pool, matrix, UNIVERSAL | EXISTENTIAL) && pool[pool.op_of(matrix)].binds(0) {
        prefix += 1;
        matrix = pool.subs_of(matrix)[0];
    }
    let sub = Sub { var: prefix - 1, t };
    let mut assumed: Vec<Lit> = Vec::new();
    for (side, f) in seq.iter() {
        if ops.has(pool, f, UNIVERSAL | EXISTENTIAL) {
            continue;
        }
        let mut l = strip(pool, ops, f, false);
        l.neg ^= side == Side::Succedent;
        assumed.push(l);
    }
    let mut clauses = Vec::new();
    triggers::flatten(pool, ops, matrix, CONJUNCTION, &mut clauses);
    let mut cost: i64 = 1;
    let (mut open, mut units) = (false, false);
    let mut disjuncts = Vec::new();
    'clauses: for c in clauses {
        disjuncts.clear();
        triggers::flatten(pool, ops, c, DISJUNCTION, &mut disjuncts);
        let mut left: Vec<Lit> = Vec::new();
        for &d in &disjuncts {
            let l = strip(pool, ops, d, true);
            match decide(pool, ops, &sub, l, &assumed) {
                Some(true) => continue 'clauses,
                Some(false) => {}
                None => {
                    if !left.iter().any(|&m| same_lit(pool, &sub, l, m)) {
                        left.push(l);
                    }
                }
            }
        }
        match left.len() {
            0 => return Some(0),
            1 => {
                units = true;
                assumed.push(left[0]);
            }
            n => {
                open = true;
                cost = cost.saturating_mul(n as i64);
            }
        }
    }
    Some(if !open && !units { -1 } else { cost })
}

/// `t` without its negations.
fn strip(pool: &TermPool, ops: &TriggerOps, mut t: TermIdx, pat: bool) -> Lit {
    let mut neg = false;
    while ops.has(pool, t, NEGATION) {
        neg = !neg;
        t = pool.subs_of(t)[0];
    }
    Lit { atom: t, neg, pat }
}

/// `Some(true)` if `l` is proved, `Some(false)` if it is refuted, `None` if undecided.
fn decide(pool: &TermPool, ops: &TriggerOps, sub: &Sub, l: Lit, assumed: &[Lit]) -> Option<bool> {
    if ops.has(pool, l.atom, TRUTH) {
        return Some(!l.neg);
    }
    if ops.has(pool, l.atom, FALSITY) {
        return Some(l.neg);
    }
    let leaf = |(a, pat): Atom| {
        (pat && pool[a].loose() > 0 && pool[pool.op_of(a)].var_index() == Some(sub.var as u64))
            .then_some((sub.t, false))
    };
    let eq = |x: Atom, y: Atom| same(pool, sub, x, y, 0);
    let arith = &ops.arith;
    if ops.has(pool, l.atom, EQUALITY) {
        let s = pool.subs_of(l.atom);
        if same(pool, sub, (s[0], l.pat), (s[1], l.pat), 0) {
            return Some(!l.neg);
        }
        // sides that differ by a constant (KeY's `HandleArith`, `a == b`)
        let side = |i: usize| arith.poly(pool, (s[i], l.pat), &leaf, &eq);
        if let (Some(a), Some(b)) = (side(0), side(1))
            && let Some(d) = arith.difference(a, b, &eq)
        {
            return Some((d == 0) != l.neg);
        }
    }
    if let Some(b) = arith.decide(pool, (l.atom, l.pat), l.neg, &leaf, &eq) {
        return Some(b);
    }
    for a in assumed {
        if same(pool, sub, (l.atom, l.pat), (a.atom, a.pat), 0) {
            return Some(a.neg == l.neg);
        }
        let from = arith.decide_from(
            pool,
            (l.atom, l.pat),
            l.neg,
            (a.atom, a.pat),
            a.neg,
            &leaf,
            &eq,
        );
        if from.is_some() {
            return from;
        }
    }
    None
}

fn same_lit(pool: &TermPool, sub: &Sub, a: Lit, b: Lit) -> bool {
    a.neg == b.neg && same(pool, sub, (a.atom, a.pat), (b.atom, b.pat), 0)
}

/// The first variable of the prefix (its index in the context of the matrix) read as `t`.
struct Sub {
    var: u32,
    t: TermIdx,
}

/// Whether `a` and `b` are the same term, at `depth` binders below the context of the matrix,
/// with the terms of the matrix (`pat`) read with [`Sub`].
fn same(
    pool: &TermPool,
    sub: &Sub,
    (a, pa): (TermIdx, bool),
    (b, pb): (TermIdx, bool),
    depth: u32,
) -> bool {
    // a term of the matrix without variables of the context reads as itself
    let pa = pa && pool[a].loose() > depth;
    let pb = pb && pool[b].loose() > depth;
    if !pa && !pb {
        return a == b;
    }
    let var = |x: TermIdx| {
        pool[pool.op_of(x)]
            .var_index()
            .filter(|&k| k >= depth as u64)
            .map(|k| (k - depth as u64) as u32)
    };
    let (va, vb) = (pa.then(|| var(a)).flatten(), pb.then(|| var(b)).flatten());
    if va == Some(sub.var) {
        return same(pool, sub, (sub.t, false), (b, pb), depth);
    }
    if vb == Some(sub.var) {
        return same(pool, sub, (a, pa), (sub.t, false), depth);
    }
    if va.is_some() || vb.is_some() {
        // another variable of the prefix: only equal to itself
        return pa && pb && va == vb;
    }
    if pool.op_of(a) != pool.op_of(b) {
        return false;
    }
    let op = &pool[pool.op_of(a)];
    pool.subs_of(a)
        .iter()
        .zip(pool.subs_of(b))
        .enumerate()
        .all(|(i, (&x, &y))| same(pool, sub, (x, pa), (y, pb), depth + u32::from(op.binds(i))))
}
