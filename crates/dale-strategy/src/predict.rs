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
//! literals are compared with `x` read as `t`. As in KeY (`Instantiation.record`, which applies
//! the whole substitution its trigger found to the matrix), the other variables of the prefix
//! that the trigger's match bound are read as their terms too ([`predict_cached`]'s `more`):
//! instantiating `x` of `\forall x. \forall y. (not bird(x) or not snail(y) or not eats(x, y))`
//! with the match `x := b, y := s` of a trigger `bird(x), snail(y)` predicts the unit
//! `not eats(b, s)`, not a split. The instance itself still binds only `x`. Literals with
//! variables no match bound are never decided.
//!
//! Integer comparisons (and equations of integers) are decided by the `arith` module, on their
//! own (`1 <= 2`, `t < t + 1`) and from an assumed comparison (`t <= c` from `t <= c - 1`), as
//! KeY's `IntegerTheorySupport` does with `HandleArith`.
//!
//! TODO: KeY normalises the literals modulo the goal's equations (its `Congruence`); here they
//! are compared syntactically.
//!
//! A worker keeps the assumed literals of the goal it works on ([`Assumed`], in its
//! [`InstCache`](crate::InstCache)), indexed by a structural hash of their atoms, so that a
//! literal of the matrix is only compared with the assumed literals that can be equal to it and
//! with the comparisons, rather than with all of them. The prediction is the same: the first
//! assumed literal (in the order of the goal) that decides a literal decides it either way.
//!
//! The worker also keeps, for the goal, what the goal decides of each literal of a matrix by the
//! terms its variables are read as: the many matches and instances predicted on a goal decide
//! the same literals with the same terms again and again (95% of the decisions on PUZ031p1). And
//! it keeps each formula's matrix as clauses of literals, for any goal.

use std::hash::{Hash, Hasher};
use std::rc::Rc;

use dale_logic::{Sequent, Side, TermIdx, TermPool};
use smallvec::SmallVec;

use crate::arith::Atom;
use crate::hash::FxMap;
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
    let mut a = Assumed::default();
    a.set_goal(pool, ops, seq);
    predict_with(pool, ops, &mut a, formula, t, &[])
}

/// The assumed literals of a goal, indexed (see the module docs). Kept by a worker and refilled
/// when it asks about another goal.
#[derive(Default)]
pub(crate) struct Assumed {
    /// The goal the literals are of; holding its sequent keeps the address of its sides unique.
    goal: Option<Sequent>,
    lits: Vec<Lit>,
    /// The literals by the hash of their atom ([`ground_hash`]), in order.
    by_hash: FxMap<u64, SmallVec<[u32; 2]>>,
    /// The literals whose atom is a comparison, in order.
    comparisons: Vec<u32>,
    /// [`ground_hash`] of the terms hashed so far.
    hashes: FxMap<TermIdx, u64>,
    /// What the goal decides of a literal of a matrix ([`decide_by_goal`]), by the literal and
    /// the terms its variables of the prefix are read as.
    decided: FxMap<DecisionKey, Option<bool>>,
    /// The matrices of the formulas predicted so far (of any goal).
    matrices: FxMap<TermIdx, Rc<Matrix>>,
}

/// A literal of a matrix (its atom and negation) and the terms its variables of the prefix are
/// read as, in the order of their de Bruijn indices (`None`: not bound).
type DecisionKey = (TermIdx, bool, SmallVec<[Option<TermIdx>; 4]>);

impl Assumed {
    /// Forgets everything: the indices may denote other terms in another pool.
    pub(crate) fn clear(&mut self) {
        *self = Assumed::default();
    }

    /// Makes `seq` the goal, unless it is already.
    fn set_goal(&mut self, pool: &TermPool, ops: &TriggerOps, seq: &Sequent) {
        let same_side =
            |a: &[TermIdx], b: &[TermIdx]| a.as_ptr() == b.as_ptr() && a.len() == b.len();
        if self.goal.as_ref().is_some_and(|g| {
            same_side(g.antecedent(), seq.antecedent()) && same_side(g.succedent(), seq.succedent())
        }) {
            return;
        }
        if self.hashes.len() > 1 << 20 {
            self.hashes.clear();
        }
        self.goal = Some(seq.clone());
        self.decided.clear();
        self.lits.clear();
        self.by_hash.clear();
        self.comparisons.clear();
        for (side, f) in seq.iter() {
            if ops.has(pool, f, UNIVERSAL | EXISTENTIAL) {
                continue;
            }
            let mut l = strip(pool, ops, f, false);
            l.neg ^= side == Side::Succedent;
            let i = self.lits.len() as u32;
            let h = ground_hash(pool, &mut self.hashes, l.atom);
            self.by_hash.entry(h).or_default().push(i);
            if ops.arith.is_comparison(pool, l.atom) {
                self.comparisons.push(i);
            }
            self.lits.push(l);
        }
    }
}

/// A hash of the structure of `t`: equal for terms that [`same`] relates (operators, with their
/// variables, and the hashes of the arguments).
fn ground_hash(pool: &TermPool, memo: &mut FxMap<TermIdx, u64>, t: TermIdx) -> u64 {
    if let Some(&h) = memo.get(&t) {
        return h;
    }
    let subs: SmallVec<[u64; 4]> = pool
        .subs_of(t)
        .iter()
        .map(|&s| ground_hash(pool, memo, s))
        .collect();
    let h = combine(pool, t, &subs);
    memo.insert(t, h);
    h
}

fn combine(pool: &TermPool, t: TermIdx, subs: &[u64]) -> u64 {
    let mut h = dale_util::hash::Fx::default();
    pool.op_of(t).hash(&mut h);
    subs.hash(&mut h);
    h.finish()
}

/// [`ground_hash`] of the matrix term `t` read with `sub`, at `depth` binders below the context
/// of the matrix; `None` if it has another variable of the prefix, so that it equals no term of
/// the goal.
fn pattern_hash(
    pool: &TermPool,
    memo: &mut FxMap<TermIdx, u64>,
    sub: &Sub,
    t: TermIdx,
    depth: u32,
) -> Option<u64> {
    if pool[t].loose() <= depth {
        return Some(ground_hash(pool, memo, t));
    }
    if let Some(k) = pool[pool.op_of(t)]
        .var_index()
        .filter(|&k| k >= depth as u64)
    {
        return sub
            .get((k - depth as u64) as u32)
            .map(|x| ground_hash(pool, memo, x));
    }
    let op = &pool[pool.op_of(t)];
    let mut subs: SmallVec<[u64; 4]> = SmallVec::new();
    for (i, &s) in pool.subs_of(t).iter().enumerate() {
        subs.push(pattern_hash(
            pool,
            memo,
            sub,
            s,
            depth + u32::from(op.binds(i)),
        )?);
    }
    Some(combine(pool, t, &subs))
}

/// [`predict`] with the worker's assumed literals, and with the other variables of the prefix
/// read as `more` binds them (indices in the context of the matrix; see the module docs).
pub(crate) fn predict_cached(
    pool: &TermPool,
    ops: &TriggerOps,
    assumed: &mut Assumed,
    seq: &Sequent,
    formula: TermIdx,
    t: TermIdx,
    more: &[(u32, TermIdx)],
) -> Option<i64> {
    assumed.set_goal(pool, ops, seq);
    predict_with(pool, ops, assumed, formula, t, more)
}

fn predict_with(
    pool: &TermPool,
    ops: &TriggerOps,
    a: &mut Assumed,
    formula: TermIdx,
    t: TermIdx,
    more: &[(u32, TermIdx)],
) -> Option<i64> {
    if !ops.has(pool, formula, UNIVERSAL) {
        return None;
    }
    let m = match a.matrices.get(&formula) {
        Some(m) => m.clone(),
        None => {
            let m = Rc::new(Matrix::of(pool, ops, formula));
            a.matrices.insert(formula, m.clone());
            m
        }
    };
    let var = m.var;
    let mut binds: SmallVec<[(u32, TermIdx); 4]> = SmallVec::from_slice(&[(var, t)]);
    binds.extend(more.iter().copied().filter(|&(v, _)| v < var));
    let sub = Sub { binds };
    // the units the clauses refine to, assumed after the goal's literals
    let mut units: Vec<Lit> = Vec::new();
    let mut cost: i64 = 1;
    let (mut open, mut has_units) = (false, false);
    let mut left: Vec<Lit> = Vec::new();
    'clauses: for c in &m.clauses {
        left.clear();
        for (l, vars) in c {
            let l = *l;
            match decide(pool, ops, &sub, l, vars, a, &units) {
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
                has_units = true;
                units.push(left[0]);
            }
            n => {
                open = true;
                cost = cost.saturating_mul(n as i64);
            }
        }
    }
    Some(if !open && !has_units { -1 } else { cost })
}

/// The matrix of a universal formula as a prediction reads it: its clauses of literals, each
/// with the variables of the prefix in it.
struct Matrix {
    /// The variable instantiated: the outermost of the prefix (in the context of the matrix).
    var: u32,
    clauses: Vec<Vec<(Lit, SmallVec<[u32; 4]>)>>,
}

impl Matrix {
    fn of(pool: &TermPool, ops: &TriggerOps, formula: TermIdx) -> Matrix {
        let mut prefix = 0u32;
        let mut matrix = formula;
        while ops.has(pool, matrix, UNIVERSAL | EXISTENTIAL) && pool[pool.op_of(matrix)].binds(0) {
            prefix += 1;
            matrix = pool.subs_of(matrix)[0];
        }
        let prefix_mask = if prefix >= 64 {
            u64::MAX
        } else {
            (1 << prefix) - 1
        };
        let mut clauses = Vec::new();
        triggers::flatten(pool, ops, matrix, CONJUNCTION, &mut clauses);
        let mut disjuncts = Vec::new();
        let clauses = clauses
            .into_iter()
            .map(|c| {
                disjuncts.clear();
                triggers::flatten(pool, ops, c, DISJUNCTION, &mut disjuncts);
                disjuncts
                    .iter()
                    .map(|&d| {
                        let l = strip(pool, ops, d, true);
                        let mut vars = SmallVec::new();
                        let mut mask = pool[l.atom].free_mask() & prefix_mask;
                        while mask != 0 {
                            vars.push(mask.trailing_zeros());
                            mask &= mask - 1;
                        }
                        (l, vars)
                    })
                    .collect()
            })
            .collect();
        Matrix {
            var: prefix - 1,
            clauses,
        }
    }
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

/// `Some(true)` if `l` is proved, `Some(false)` if it is refuted, `None` if undecided: by itself,
/// or by the first literal of the goal (`a`), then of `units`, that decides it. What the goal
/// decides is kept in `a` for the terms `sub` binds the variables of `l` to (see [`Assumed`]).
fn decide(
    pool: &TermPool,
    ops: &TriggerOps,
    sub: &Sub,
    l: Lit,
    vars: &[u32],
    a: &mut Assumed,
    units: &[Lit],
) -> Option<bool> {
    if ops.has(pool, l.atom, TRUTH) {
        return Some(!l.neg);
    }
    if ops.has(pool, l.atom, FALSITY) {
        return Some(l.neg);
    }
    // the terms the variables of the prefix in `l` are read as (`None`: not bound)
    let key: DecisionKey = (l.atom, l.neg, vars.iter().map(|&v| sub.get(v)).collect());
    let by_goal = match a.decided.get(&key) {
        Some(&d) => d,
        None => {
            let d = decide_by_goal(pool, ops, sub, l, a);
            a.decided.insert(key, d);
            d
        }
    };
    by_goal.or_else(|| units.iter().find_map(|m| decide_by(pool, ops, sub, l, m)))
}

/// [`decide`] by `l` itself and by the goal's literals only.
fn decide_by_goal(
    pool: &TermPool,
    ops: &TriggerOps,
    sub: &Sub,
    l: Lit,
    a: &mut Assumed,
) -> Option<bool> {
    let arith = &ops.arith;
    let leaf = |(a, pat): Atom| leaf(pool, sub, (a, pat));
    let eq = |x: Atom, y: Atom| same(pool, sub, x, y, 0);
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
    // the goal's literals that can decide `l`, in order: those whose atom may be the same, and
    // the comparisons
    let same_hash = if l.pat {
        pattern_hash(pool, &mut a.hashes, sub, l.atom, 0)
    } else {
        Some(ground_hash(pool, &mut a.hashes, l.atom))
    };
    let empty = SmallVec::new();
    let bucket = same_hash.and_then(|h| a.by_hash.get(&h)).unwrap_or(&empty);
    let (mut i, mut j) = (0, 0);
    loop {
        let next = match (bucket.get(i), a.comparisons.get(j)) {
            (None, None) => break,
            (Some(&x), Some(&y)) if x == y => {
                i += 1;
                j += 1;
                x
            }
            (Some(&x), Some(&y)) if x < y => {
                i += 1;
                x
            }
            (Some(&x), None) => {
                i += 1;
                x
            }
            (_, Some(&y)) => {
                j += 1;
                y
            }
        };
        if let Some(b) = decide_by(pool, ops, sub, l, &a.lits[next as usize]) {
            return Some(b);
        }
    }
    None
}

/// Whether the literal `m` proves (`Some(true)`) or refutes `l`.
fn decide_by(pool: &TermPool, ops: &TriggerOps, sub: &Sub, l: Lit, m: &Lit) -> Option<bool> {
    if same(pool, sub, (l.atom, l.pat), (m.atom, m.pat), 0) {
        return Some(m.neg == l.neg);
    }
    ops.arith.decide_from(
        pool,
        (l.atom, l.pat),
        l.neg,
        (m.atom, m.pat),
        m.neg,
        &|x: Atom| leaf(pool, sub, x),
        &|x: Atom, y: Atom| same(pool, sub, x, y, 0),
    )
}

/// A variable of the matrix as the term [`Sub`] reads it as, for the `arith` module.
fn leaf(pool: &TermPool, sub: &Sub, (a, pat): Atom) -> Option<(TermIdx, bool)> {
    if !pat || pool[a].loose() == 0 {
        return None;
    }
    let k = pool[pool.op_of(a)].var_index()?;
    sub.get(u32::try_from(k).ok()?).map(|x| (x, false))
}

fn same_lit(pool: &TermPool, sub: &Sub, a: Lit, b: Lit) -> bool {
    a.neg == b.neg && same(pool, sub, (a.atom, a.pat), (b.atom, b.pat), 0)
}

/// The variables of the prefix that are read as terms (indices in the context of the matrix):
/// the first one as the instance, others as the trigger's match bound them.
struct Sub {
    binds: SmallVec<[(u32, TermIdx); 4]>,
}

impl Sub {
    fn get(&self, v: u32) -> Option<TermIdx> {
        self.binds.iter().find(|&&(w, _)| w == v).map(|&(_, t)| t)
    }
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
    if let Some(x) = va.and_then(|v| sub.get(v)) {
        return same(pool, sub, (x, false), (b, pb), depth);
    }
    if let Some(x) = vb.and_then(|v| sub.get(v)) {
        return same(pool, sub, (a, pa), (x, false), depth);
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
