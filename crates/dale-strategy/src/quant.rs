//! The builtins that look at the shape of normal forms and at quantified variables: `left_spine`,
//! `matrix`, `eliminable_quantifier`, `splittable_quantified`, `literals_smaller_than` and
//! `clauses_smaller_than`. They follow KeY's `FormulaTermFeatures` (clauses), `EliminableQuantifierTF`,
//! `SplittableQuantifiedFormulaFeature`, `QuanEliminationAnalyser`, `LiteralsSmallerThanFeature`
//! and `ClausesSmallerThanFeature`.
//!
//! KeY names quantified variables; here they are de Bruijn indices. A variable is identified by
//! its index relative to one context (the matrix of a quantifier prefix, or the and/or node below
//! it), and the subformulas looked at are only reached through `and`, `or` and `not`, which bind
//! nothing, so the index stays the same in all of them.
//!
//! The order of binary integer relations in `LiteralsSmallerThanFeature` (`<=`, `>=` and `=` on
//! integers, by their polynomials) needs the operators of an integer theory: it is only used by
//! `int_literals_smaller_than` and `int_clauses_smaller_than`, which also take `leq, geq`.

use std::cmp::Ordering;

use dale_logic::arith_shape::PolyCmp;
use dale_logic::{BigInt, OpDeclId, TermIdx, TermOrder, TermPool};
use smallvec::SmallVec;

fn decl(pool: &TermPool, t: TermIdx) -> OpDeclId {
    pool[pool.op_of(t)].decl()
}

/// The arguments of `t` if it is an application of the binary operator `op`.
fn bin(pool: &TermPool, t: TermIdx, op: OpDeclId) -> Option<(TermIdx, TermIdx)> {
    match *pool.subs_of(t) {
        [a, b] if decl(pool, t) == op => Some((a, b)),
        _ => None,
    }
}

/// The argument of `t` if it is an application of the unary operator `op`.
fn un(pool: &TermPool, t: TermIdx, op: OpDeclId) -> Option<TermIdx> {
    match *pool.subs_of(t) {
        [a] if decl(pool, t) == op => Some(a),
        _ => None,
    }
}

/// `t` is the bound variable with index `k`.
fn is_var(pool: &TermPool, t: TermIdx, k: u32) -> bool {
    pool[pool.op_of(t)].var_index() == Some(u64::from(k))
}

/// The bound variable with index `k` occurs in `t`.
fn free(pool: &TermPool, t: TermIdx, k: u32) -> bool {
    pool[t].may_have_free(k)
}

/// `left_spine(t, op)`: the operands of the left-nested chain `op(op(x1, x2), x3)`, from the
/// left. A term that is not built by `op` is a chain of one.
pub(crate) fn left_spine(pool: &TermPool, mut t: TermIdx, op: OpDeclId) -> SmallVec<[TermIdx; 8]> {
    let mut out = SmallVec::new();
    while let Some((l, r)) = bin(pool, t, op) {
        out.push(r);
        t = l;
    }
    out.push(t);
    out.reverse();
    out
}

/// `operands(t, op)`: the operands of the `op` tree `t` in any nesting (KeY's `rec(op, ..)`),
/// from the left. A term that is not built by `op` is a tree of one.
pub(crate) fn operands(pool: &TermPool, t: TermIdx, op: OpDeclId) -> SmallVec<[TermIdx; 8]> {
    let mut out = SmallVec::new();
    let mut stack: SmallVec<[TermIdx; 8]> = smallvec::smallvec![t];
    while let Some(t) = stack.pop() {
        match bin(pool, t, op) {
            Some((a, b)) => {
                stack.push(b);
                stack.push(a);
            }
            None => out.push(t),
        }
    }
    out
}

/// `matrix(t)`: `t` without its leading unary binders (the quantifier prefix).
pub(crate) fn matrix(pool: &TermPool, mut t: TermIdx) -> TermIdx {
    loop {
        let op = &pool[pool.op_of(t)];
        match *pool.subs_of(t) {
            [a] if op.binds(0) => t = a,
            _ => return t,
        }
    }
}

/// The number of leading unary binders of `t`, the ones [`matrix`] strips (KeY's
/// `rec(quantifiedFor, ...)` over a formula counts its leading quantifiers this way).
pub(crate) fn binder_prefix(pool: &TermPool, mut t: TermIdx) -> i64 {
    let mut n = 0;
    loop {
        let op = &pool[pool.op_of(t)];
        match *pool.subs_of(t) {
            [a] if op.binds(0) => {
                n += 1;
                t = a;
            }
            _ => return n,
        }
    }
}

/// The operators `all, exists, eq, not, and, or` of the quantifier analyses, and, for the literal
/// order of an integer theory, `leq, geq`.
#[derive(Clone, Copy, Debug)]
pub(crate) struct QuantOps {
    not: OpDeclId,
    and: OpDeclId,
    or: OpDeclId,
    all: OpDeclId,
    exists: OpDeclId,
    eq: OpDeclId,
    int_rel: Option<(OpDeclId, OpDeclId)>,
}

/// Where the find of a candidate is: the terms from the formula down to (excluding) the find
/// term, each with the argument index the way continues in, and the find term.
pub(crate) struct Focus<'a> {
    pub(crate) ancestors: &'a [(TermIdx, u16)],
    pub(crate) find: Option<TermIdx>,
}

impl QuantOps {
    pub(crate) fn from_ops(ops: &[OpDeclId]) -> Option<Self> {
        match *ops {
            [all, exists, eq, not, and, or] => Some(QuantOps {
                not,
                and,
                or,
                all,
                exists,
                eq,
                int_rel: None,
            }),
            [.., leq, geq] if ops.len() == 8 => Some(QuantOps {
                int_rel: Some((leq, geq)),
                ..Self::from_ops(&ops[..6])?
            }),
            _ => None,
        }
    }

    /// `Some(true)` for an `exists`, `Some(false)` for an `all`.
    fn quantifier(&self, pool: &TermPool, t: TermIdx) -> Option<bool> {
        match *pool.subs_of(t) {
            [_] if decl(pool, t) == self.exists => Some(true),
            [_] if decl(pool, t) == self.all => Some(false),
            _ => None,
        }
    }

    /// The connective that splits a path set for the quantifier kind: KeY's paths through the
    /// matrix are conjunctive for `all` (`and` joins them) and disjunctive for `exists`.
    fn conns(&self, ex: bool) -> (OpDeclId, OpDeclId) {
        if ex {
            (self.or, self.and)
        } else {
            (self.and, self.or)
        }
    }

    /// `eq(var k, r)` or `eq(l, var k)` where the other side does not mention `var k`.
    fn defining_equation(&self, pool: &TermPool, t: TermIdx, k: u32) -> bool {
        match bin(pool, t, self.eq) {
            Some((l, r)) => {
                (is_var(pool, l, k) && !free(pool, r, k))
                    || (is_var(pool, r, k) && !free(pool, l, k))
            }
            None => false,
        }
    }

    /// A literal that fixes `var k` on its path: a defining equation below `exists`, a negated
    /// one below `all`.
    fn defining_literal(&self, pool: &TermPool, t: TermIdx, k: u32, ex: bool) -> bool {
        if ex {
            self.defining_equation(pool, t, k)
        } else {
            un(pool, t, self.not).is_some_and(|e| self.defining_equation(pool, e, k))
        }
    }

    /// KeY's `isDefinition`: below `exists` also a disjunction of defining equations.
    fn definition(&self, pool: &TermPool, t: TermIdx, k: u32, ex: bool) -> bool {
        match bin(pool, t, self.or) {
            Some((a, b)) if ex => {
                self.definition(pool, a, k, ex) && self.definition(pool, b, k, ex)
            }
            _ => self.defining_literal(pool, t, k, ex),
        }
    }

    /// `var k` is fixed by a defining literal on every path through `m`.
    fn all_paths(&self, pool: &TermPool, m: TermIdx, k: u32, ex: bool) -> bool {
        let (split, join) = self.conns(ex);
        if let Some((a, b)) = bin(pool, m, split) {
            return self.all_paths(pool, a, k, ex) && self.all_paths(pool, b, k, ex);
        }
        if let Some((a, b)) = bin(pool, m, join) {
            return self.all_paths(pool, a, k, ex) || self.all_paths(pool, b, k, ex);
        }
        self.defining_literal(pool, m, k, ex)
    }

    /// `var k` is fixed by a defining literal on every path through `m` it occurs on.
    fn some_paths(&self, pool: &TermPool, m: TermIdx, k: u32, ex: bool) -> bool {
        if !free(pool, m, k) {
            return true;
        }
        let (split, join) = self.conns(ex);
        if let Some((a, b)) = bin(pool, m, split) {
            return self.some_paths(pool, a, k, ex) && self.some_paths(pool, b, k, ex);
        }
        if let Some((a, b)) = bin(pool, m, join) {
            return self.all_paths(pool, a, k, ex)
                || self.all_paths(pool, b, k, ex)
                || (self.some_paths(pool, a, k, ex) && self.some_paths(pool, b, k, ex));
        }
        self.defining_literal(pool, m, k, ex)
    }

    /// `eliminable_quantifier(t, ..)` (KeY's `EliminableQuantifierTF`): `t` is a quantifier
    /// whose variable is fixed by a defining literal on every path through its matrix. The
    /// matrix is below the run of quantifiers of the same kind; another quantifier there makes
    /// it `false`.
    pub(crate) fn eliminable_quantifier(&self, pool: &TermPool, t: TermIdx) -> bool {
        let Some(ex) = self.quantifier(pool, t) else {
            return false;
        };
        let kind = decl(pool, t);
        let mut m = pool.subs_of(t)[0];
        // the index of the variable of `t` in `m`
        let mut k = 0;
        while decl(pool, m) == kind && pool.subs_of(m).len() == 1 {
            m = pool.subs_of(m)[0];
            k += 1;
        }
        self.quantifier(pool, m).is_none() && self.all_paths(pool, m, k, ex)
    }

    /// `splittable_quantified(f, all, exists, and, or)` (KeY's
    /// `SplittableQuantifiedFormulaFeature`): below the quantifier prefix of `f` is an `and` whose
    /// sides share no existential variable, or an `or` whose sides share existential variables
    /// only. The operators are given as `[all, exists, and, or]`.
    pub(crate) fn splittable_quantified(
        pool: &TermPool,
        ops: &[OpDeclId],
        f: TermIdx,
    ) -> Option<bool> {
        let &[all, exists, and, or] = ops else {
            return None;
        };
        // `not` and `eq` are not looked at
        let q = QuantOps {
            all,
            exists,
            eq: all,
            not: all,
            and,
            or,
            int_rel: None,
        };
        Some(q.splittable(pool, f))
    }

    fn splittable(&self, pool: &TermPool, mut f: TermIdx) -> bool {
        // per binder of the prefix, outermost first: is it an `exists`
        let mut prefix: SmallVec<[bool; 8]> = SmallVec::new();
        while let Some(ex) = self.quantifier(pool, f) {
            prefix.push(ex);
            f = pool.subs_of(f)[0];
        }
        let n = prefix.len();
        // index `k` at the and/or node is the `k`-th binder upwards; indices past the prefix are
        // bound outside `f` (when `f` is not a whole formula), which KeY counts as universal
        let existential = |k: u32| (k as usize) < n && prefix[n - 1 - k as usize];
        let (conj, a, b) = match (bin(pool, f, self.and), bin(pool, f, self.or)) {
            (Some((a, b)), _) => (true, a, b),
            (_, Some((a, b))) => (false, a, b),
            _ => return false,
        };
        let loose = pool[a].loose().min(pool[b].loose()).min(64);
        let mut shared = (0..loose).filter(|&k| free(pool, a, k) && free(pool, b, k));
        if conj {
            shared.all(|k| !existential(k))
        } else {
            shared.all(existential)
        }
    }

    /// KeY's `QuanEliminationAnalyser.eliminableDefinition`: how many quantifiers up from the
    /// matrix around the find the quantifier is whose variable `def` defines (and which can be
    /// eliminated); `u32::MAX` if `def` is no such definition. The matrix is reached from the find
    /// through `and` and `or` only.
    fn eliminable_definition(&self, pool: &TermPool, def: TermIdx, focus: &Focus<'_>) -> u32 {
        let Some(find) = focus.find else {
            return u32::MAX;
        };
        let anc = focus.ancestors;
        let mut level = anc.len();
        while level > 0 && [self.and, self.or].contains(&decl(pool, anc[level - 1].0)) {
            level -= 1;
        }
        if level == 0 {
            return u32::MAX;
        }
        let matrix = anc.get(level).map_or(find, |&(t, _)| t);
        let mut q = level - 1;
        let kind = decl(pool, anc[q].0);
        let Some(ex) = self.quantifier(pool, anc[q].0) else {
            return u32::MAX;
        };
        let shape = (0..pool[def].loose().min(64))
            .any(|k| free(pool, def, k) && self.definition(pool, def, k, ex));
        if !shape || (ex && self.below_or(pool, def, find)) {
            return u32::MAX;
        }
        let mut dist = 0;
        loop {
            if self.definition(pool, def, dist, ex) && self.some_paths(pool, matrix, dist, ex) {
                return dist;
            }
            if q == 0 {
                return u32::MAX;
            }
            q -= 1;
            if decl(pool, anc[q].0) != kind {
                return u32::MAX;
            }
            dist += 1;
        }
    }

    /// `t` is a direct argument of an `or` in the and/or structure of `env`.
    fn below_or(&self, pool: &TermPool, t: TermIdx, env: TermIdx) -> bool {
        if let Some((a, b)) = bin(pool, env, self.or)
            && (a == t || b == t)
        {
            return true;
        }
        match bin(pool, env, self.or).or_else(|| bin(pool, env, self.and)) {
            Some((a, b)) => self.below_or(pool, t, a) || self.below_or(pool, t, b),
            None => false,
        }
    }

    fn strip_not(&self, pool: &TermPool, mut t: TermIdx) -> TermIdx {
        while let Some(a) = un(pool, t, self.not) {
            t = a;
        }
        t
    }

    /// The literal order of KeY's `LiteralsSmallerThanFeature`: eliminable definitions (the
    /// closer the quantifier, the bigger) come last, then literals with bound variables before
    /// closed ones, then the term order without negations.
    fn literal_less(
        &self,
        pool: &TermPool,
        order: &TermOrder,
        a: TermIdx,
        b: TermIdx,
        focus: &Focus<'_>,
    ) -> bool {
        let (da, db) = (
            self.eliminable_definition(pool, a, focus),
            self.eliminable_definition(pool, b, focus),
        );
        if da != db {
            return da > db;
        }
        match (pool[a].is_closed(), pool[b].is_closed()) {
            (true, false) => return false,
            (false, true) => return true,
            _ => {}
        }
        let (a, b) = (self.strip_not(pool, a), self.strip_not(pool, b));
        if let Some(less) = self.int_relation_less(pool, order, a, b) {
            return less;
        }
        order.less(pool, a, b)
    }

    /// KeY's `formulaKind`: `1` for `leq`, `2` for `geq`, `3` for an equation of integers; `None`
    /// for anything else, or without the integer operators.
    fn int_relation_kind(&self, pool: &TermPool, t: TermIdx) -> Option<u8> {
        let (leq, geq) = self.int_rel?;
        let d = decl(pool, t);
        if d == leq {
            Some(1)
        } else if d == geq {
            Some(2)
        } else if let Some((l, r)) = bin(pool, t, self.eq)
            && pool.is_int(l)
            && pool.is_int(r)
        {
            Some(3)
        } else {
            None
        }
    }

    /// The order of integer relations in KeY's `LiteralsSmallerThanFeature` (negations stripped):
    /// they come after the other literals; two of them by their left sides, then the monomials
    /// of their right sides, then the values of the right sides, then their kind. `None` if
    /// that leaves them equal, or neither is an integer relation: the term order decides.
    fn int_relation_less(
        &self,
        pool: &TermPool,
        order: &TermOrder,
        a: TermIdx,
        b: TermIdx,
    ) -> Option<bool> {
        let Some(kb) = self.int_relation_kind(pool, b) else {
            return self.int_relation_kind(pool, a).map(|_| false);
        };
        let Some(ka) = self.int_relation_kind(pool, a) else {
            return Some(true);
        };
        // KeY's `compare`: incomparable terms count as equal
        let cmp = |x, y| order.compare(pool, x, y).unwrap_or(Ordering::Equal);
        let ([al, ar], [bl, br]) = (pool.subs_of(a), pool.subs_of(b)) else {
            return None;
        };
        let (al, ar, bl, br) = (*al, *ar, *bl, *br);
        match cmp(al, bl) {
            Ordering::Equal => {}
            o => return Some(o == Ordering::Less),
        }
        let (xs, ys) = (pool.summands_from_right(ar), pool.summands_from_right(br));
        for (&x, &y) in xs.iter().zip(&ys) {
            match cmp(x, y) {
                Ordering::Equal => {}
                o => return Some(o == Ordering::Less),
            }
        }
        match xs.len().cmp(&ys.len()) {
            Ordering::Equal => {}
            o => return Some(o == Ordering::Less),
        }
        let one = BigInt::from(1);
        let zero = BigInt::from(0);
        let lt = |x, y| pool.poly_cmp(PolyCmp::Lt, x, &one, y, &one, &zero) == Some(true);
        if lt(ar, br) {
            return Some(true);
        }
        if lt(br, ar) {
            return Some(false);
        }
        match ka.cmp(&kb) {
            Ordering::Equal => None,
            o => Some(o == Ordering::Less),
        }
    }

    /// `literals_smaller_than(a, b, ..)`: every disjunct of `a` is smaller than every disjunct
    /// of `b` in the literal order.
    pub(crate) fn literals_less(
        &self,
        pool: &TermPool,
        order: &TermOrder,
        a: TermIdx,
        b: TermIdx,
        focus: &Focus<'_>,
    ) -> bool {
        let (xs, ys) = (
            self.operands(pool, a, self.or),
            self.operands(pool, b, self.or),
        );
        xs.iter().all(|&x| {
            ys.iter()
                .all(|&y| self.literal_less(pool, order, x, y, focus))
        })
    }

    /// `clauses_smaller_than(a, b, ..)`: every conjunct of `a` is smaller than every conjunct of
    /// `b` in the clause order of KeY's `ClausesSmallerThanFeature`: eliminable definitions
    /// last, then literals before disjunctions; literals by the literal order, disjunctions by
    /// the term order.
    pub(crate) fn clauses_less(
        &self,
        pool: &TermPool,
        order: &TermOrder,
        a: TermIdx,
        b: TermIdx,
        focus: &Focus<'_>,
    ) -> bool {
        let (xs, ys) = (
            self.operands(pool, a, self.and),
            self.operands(pool, b, self.and),
        );
        xs.iter().all(|&x| {
            ys.iter().all(|&y| {
                let (dx, dy) = (
                    self.eliminable_definition(pool, x, focus),
                    self.eliminable_definition(pool, y, focus),
                );
                if dx != dy {
                    return dx > dy;
                }
                match (
                    bin(pool, x, self.or).is_some(),
                    bin(pool, y, self.or).is_some(),
                ) {
                    (true, true) => order.less(pool, x, y),
                    (true, false) => false,
                    (false, true) => true,
                    (false, false) => self.literal_less(pool, order, x, y, focus),
                }
            })
        })
    }

    /// The operands of the `op` tree `t`, in any nesting.
    fn operands(&self, pool: &TermPool, t: TermIdx, op: OpDeclId) -> SmallVec<[TermIdx; 8]> {
        operands(pool, t, op)
    }
}
