//! Integer arithmetic for quantifier instantiation (step 6 of the gamma plan): polynomials over
//! the theories' `\comparisons`, `\arithmetic`, `\numerals` and `\digits` roles, so that no
//! operator is known here by name.
//!
//! * [`ArithOps::decide`] and [`ArithOps::decide_from`] decide a comparison on its own or from
//!   an assumed one, for the cost prediction (KeY's `HandleArith`).
//! * [`ArithOps::solve`] solves `pattern = instance` for the one variable the pattern is affine
//!   in, when matching a trigger fails at an arithmetic term (KeY's
//!   `IntegerTheorySupport.solveForVariable`).
//!
//! A polynomial is a sum of monomials, each a coefficient times a product of *atoms*: the terms
//! that are not built by the arithmetic operators or a number literal. Coefficients are `i128`;
//! a term whose arithmetic overflows them is not read as a polynomial.
//!
//! Number literals are read as in KeY: `Z(_1(_2(num)))` is 21, the outermost digit the last, and
//! `Z(negLit(_1(num)))` is -1.

use dale_logic::{OpDeclId, TermIdx, TermPool};
use dale_theory::TriggerDecls;

use crate::hash::FxMap;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Role {
    Le,
    Lt,
    Ge,
    Gt,
    Add,
    Sub,
    Mul,
    Neg,
    /// The number literal `Z(...)`.
    Lit,
    /// The end of the digits.
    End,
    NegLit,
    Digit(u8),
}

/// The arithmetic roles of the operators ([`TriggerDecls`]).
#[derive(Clone, Debug, Default)]
pub struct ArithOps {
    roles: FxMap<OpDeclId, Role>,
    /// The operators to build terms with (the first declaration of each role).
    add: Option<OpDeclId>,
    mul: Option<OpDeclId>,
    neg: Option<OpDeclId>,
    lit: Option<[OpDeclId; 3]>,
    digits: Option<[OpDeclId; 10]>,
}

/// A side of a comparison: a term, of the goal or of a matrix (see [`ArithOps::decide`]).
pub(crate) type Atom = (TermIdx, bool);

/// `constant + sum of coefficient * product of atoms`, with no zero coefficients and no two
/// monomials with the same atoms (by the equality the polynomial was built with).
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Poly {
    pub constant: i128,
    pub monos: Vec<(Vec<Atom>, i128)>,
}

impl Poly {
    fn constant(c: i128) -> Self {
        Poly {
            constant: c,
            monos: Vec::new(),
        }
    }

    fn atom(a: Atom) -> Self {
        Poly {
            constant: 0,
            monos: vec![(vec![a], 1)],
        }
    }

    fn scale(mut self, k: i128) -> Option<Self> {
        self.constant = self.constant.checked_mul(k)?;
        for (_, c) in &mut self.monos {
            *c = c.checked_mul(k)?;
        }
        self.monos.retain(|(_, c)| *c != 0);
        Some(self)
    }

    fn add(mut self, o: Self, eq: &impl Fn(Atom, Atom) -> bool) -> Option<Self> {
        self.constant = self.constant.checked_add(o.constant)?;
        for (m, c) in o.monos {
            match self.monos.iter_mut().find(|(n, _)| same_mono(n, &m, eq)) {
                Some((_, d)) => *d = d.checked_add(c)?,
                None => self.monos.push((m, c)),
            }
        }
        self.monos.retain(|(_, c)| *c != 0);
        Some(self)
    }

    fn mul(&self, o: &Self, eq: &impl Fn(Atom, Atom) -> bool) -> Option<Self> {
        let mut out = Poly::constant(self.constant.checked_mul(o.constant)?);
        let terms = |p: &Poly| {
            let mut v: Vec<(Vec<Atom>, i128)> = p.monos.clone();
            v.push((Vec::new(), p.constant));
            v
        };
        for (a, x) in terms(self) {
            for (b, y) in terms(o) {
                if a.is_empty() && b.is_empty() {
                    continue;
                }
                let mut m = a.clone();
                m.extend(b.iter().copied());
                let p = Poly {
                    constant: 0,
                    monos: vec![(m, x.checked_mul(y)?)],
                };
                out = out.add(p, eq)?;
            }
        }
        Some(out)
    }

    fn sub(self, o: Self, eq: &impl Fn(Atom, Atom) -> bool) -> Option<Self> {
        self.add(o.scale(-1)?, eq)
    }

    /// The constant, if there are no monomials.
    fn as_constant(&self) -> Option<i128> {
        self.monos.is_empty().then_some(self.constant)
    }
}

/// Equal products of atoms (as multisets).
fn same_mono(a: &[Atom], b: &[Atom], eq: &impl Fn(Atom, Atom) -> bool) -> bool {
    if a.len() != b.len() {
        return false;
    }
    let mut used = vec![false; b.len()];
    a.iter()
        .all(|&x| match (0..b.len()).find(|&j| !used[j] && eq(x, b[j])) {
            Some(j) => {
                used[j] = true;
                true
            }
            None => false,
        })
}

/// A comparison as `p >= 0`.
struct Geq(Poly);

impl ArithOps {
    pub fn new(d: &TriggerDecls) -> Self {
        let mut roles = FxMap::default();
        for c in &d.comparisons {
            for (o, r) in c.iter().zip([Role::Le, Role::Lt, Role::Ge, Role::Gt]) {
                roles.insert(*o, r);
            }
        }
        for a in &d.arithmetic {
            for (o, r) in a.iter().zip([Role::Add, Role::Sub, Role::Mul, Role::Neg]) {
                roles.insert(*o, r);
            }
        }
        for n in &d.numerals {
            for (o, r) in n.iter().zip([Role::Lit, Role::End, Role::NegLit]) {
                roles.insert(*o, r);
            }
        }
        for ds in &d.digits {
            for (k, o) in ds.iter().enumerate() {
                roles.insert(*o, Role::Digit(k as u8));
            }
        }
        ArithOps {
            roles,
            add: d.arithmetic.first().map(|a| a[0]),
            mul: d.arithmetic.first().map(|a| a[2]),
            neg: d.arithmetic.first().map(|a| a[3]),
            lit: d.numerals.first().copied(),
            digits: d.digits.first().copied(),
        }
    }

    /// Whether `t` is a comparison: only those can decide another comparison
    /// ([`decide_from`](Self::decide_from)).
    pub(crate) fn is_comparison(&self, pool: &TermPool, t: TermIdx) -> bool {
        matches!(
            self.role(pool, t),
            Some(Role::Le | Role::Lt | Role::Ge | Role::Gt)
        )
    }

    fn role(&self, pool: &TermPool, t: TermIdx) -> Option<Role> {
        self.roles.get(&pool[pool.op_of(t)].decl()).copied()
    }

    /// Whether `t` is built by an arithmetic operator (the terms worth solving).
    pub(crate) fn is_arithmetic(&self, pool: &TermPool, t: TermIdx) -> bool {
        matches!(
            self.role(pool, t),
            Some(Role::Add | Role::Sub | Role::Mul | Role::Neg)
        )
    }

    /// The value of a number literal.
    pub(crate) fn literal(&self, pool: &TermPool, t: TermIdx) -> Option<i128> {
        if self.role(pool, t) != Some(Role::Lit) {
            return None;
        }
        self.digits_value(pool, *pool.subs_of(t).first()?)
    }

    fn digits_value(&self, pool: &TermPool, t: TermIdx) -> Option<i128> {
        match self.role(pool, t)? {
            Role::End => Some(0),
            Role::NegLit => self.digits_value(pool, pool.subs_of(t)[0])?.checked_neg(),
            Role::Digit(k) => self
                .digits_value(pool, pool.subs_of(t)[0])?
                .checked_mul(10)?
                .checked_add(k as i128),
            _ => None,
        }
    }

    /// `t` as a polynomial. `leaf` turns an atom into a polynomial of its own if it stands for
    /// one (a variable of a matrix read as its instance), and `eq` compares atoms.
    pub(crate) fn poly(
        &self,
        pool: &TermPool,
        t: Atom,
        leaf: &impl Fn(Atom) -> Option<Atom>,
        eq: &impl Fn(Atom, Atom) -> bool,
    ) -> Option<Poly> {
        if let Some(u) = leaf(t) {
            return self.poly(pool, u, leaf, eq);
        }
        let (term, pat) = t;
        let sub = |i: usize| self.poly(pool, (pool.subs_of(term)[i], pat), leaf, eq);
        match self.role(pool, term) {
            Some(Role::Add) => sub(0)?.add(sub(1)?, eq),
            Some(Role::Sub) => sub(0)?.sub(sub(1)?, eq),
            Some(Role::Mul) => sub(0)?.mul(&sub(1)?, eq),
            Some(Role::Neg) => sub(0)?.scale(-1),
            Some(Role::Lit) => self.literal(pool, term).map(Poly::constant),
            _ => Some(Poly::atom(t)),
        }
    }

    /// `a - b`, if it is a constant.
    pub(crate) fn difference(
        &self,
        a: Poly,
        b: Poly,
        eq: &impl Fn(Atom, Atom) -> bool,
    ) -> Option<i128> {
        a.sub(b, eq)?.as_constant()
    }

    /// A comparison as `p >= 0` (negated by `neg`); `None` if it is none.
    fn geq(
        &self,
        pool: &TermPool,
        (t, pat): Atom,
        neg: bool,
        leaf: &impl Fn(Atom) -> Option<Atom>,
        eq: &impl Fn(Atom, Atom) -> bool,
    ) -> Option<Geq> {
        let r = self.role(pool, t)?;
        if !matches!(r, Role::Le | Role::Lt | Role::Ge | Role::Gt) {
            return None;
        }
        let s = pool.subs_of(t);
        let a = self.poly(pool, (s[0], pat), leaf, eq)?;
        let b = self.poly(pool, (s[1], pat), leaf, eq)?;
        // a <= b: b - a >= 0, a < b: b - a - 1 >= 0, and the negations:
        // !(a <= b) is a > b: a - b - 1 >= 0, !(a < b) is a >= b: a - b >= 0
        let (r, neg) = match (r, neg) {
            (Role::Ge, n) => (Role::Le, n),
            (Role::Gt, n) => (Role::Lt, n),
            other => other,
        };
        let (a, b) = if matches!(self.role(pool, t)?, Role::Ge | Role::Gt) {
            (b, a)
        } else {
            (a, b)
        };
        let p = match (r, neg) {
            (Role::Le, false) => b.sub(a, eq)?,
            (Role::Lt, false) => b.sub(a, eq)?.add(Poly::constant(-1), eq)?,
            (Role::Le, true) => a.sub(b, eq)?.add(Poly::constant(-1), eq)?,
            _ => a.sub(b, eq)?,
        };
        Some(Geq(p))
    }

    /// Whether the comparison `t` (negated by `neg`) holds on its own: `Some(true)`, `Some(false)`
    /// or `None` if that depends on its atoms.
    pub(crate) fn decide(
        &self,
        pool: &TermPool,
        t: Atom,
        neg: bool,
        leaf: &impl Fn(Atom) -> Option<Atom>,
        eq: &impl Fn(Atom, Atom) -> bool,
    ) -> Option<bool> {
        let Geq(p) = self.geq(pool, t, neg, leaf, eq)?;
        p.as_constant().map(|c| c >= 0)
    }

    /// Whether the comparison `t` (negated by `neg`) follows from the assumed comparison `ax`
    /// (negated by `ax_neg`): `Some(true)` if it does, `Some(false)` if its negation does.
    /// From `a >= 0`, `p >= 0` follows if `p - a` is a constant `>= 0`.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn decide_from(
        &self,
        pool: &TermPool,
        t: Atom,
        neg: bool,
        ax: Atom,
        ax_neg: bool,
        leaf: &impl Fn(Atom) -> Option<Atom>,
        eq: &impl Fn(Atom, Atom) -> bool,
    ) -> Option<bool> {
        let Geq(a) = self.geq(pool, ax, ax_neg, leaf, eq)?;
        let Geq(p) = self.geq(pool, t, neg, leaf, eq)?;
        if p.clone()
            .sub(a.clone(), eq)?
            .as_constant()
            .is_some_and(|c| c >= 0)
        {
            return Some(true);
        }
        // the negation of p >= 0 is -p - 1 >= 0
        let np = p.scale(-1)?.add(Poly::constant(-1), eq)?;
        if np.sub(a, eq)?.as_constant().is_some_and(|c| c >= 0) {
            return Some(false);
        }
        None
    }

    /// Solves `pattern = instance` for the variable the pattern is affine in, if there is one:
    /// `var(a)` gives the variable an atom of the pattern is (`None`: a closed atom, else the
    /// pattern is not affine). The solution, `(instance - rest) / k` for the pattern `k * x +
    /// rest`, is built in `pool`; `None` if the division is not exact or there is no single
    /// variable (KeY's `IntegerTheorySupport.solveForVariable`).
    pub(crate) fn solve(
        &self,
        pool: &mut TermPool,
        pattern: TermIdx,
        instance: TermIdx,
        var: &impl Fn(&TermPool, TermIdx) -> Option<Result<u32, ()>>,
    ) -> Option<(u32, TermIdx)> {
        let eq = |a: Atom, b: Atom| a.0 == b.0;
        let none = |_: Atom| None;
        let p = self.poly(pool, (pattern, true), &none, &eq)?;
        let s = self.poly(pool, (instance, false), &none, &eq)?;
        let mut rest = Poly::constant(p.constant);
        let mut linear: Option<(u32, i128)> = None;
        for (m, c) in &p.monos {
            let vars: Vec<Option<Result<u32, ()>>> = m.iter().map(|a| var(pool, a.0)).collect();
            if vars.iter().all(Option::is_none) {
                rest = rest.add(
                    Poly {
                        constant: 0,
                        monos: vec![(m.clone(), *c)],
                    },
                    &eq,
                )?;
                continue;
            }
            match (&vars[..], linear) {
                ([Some(Ok(v))], None) => linear = Some((*v, *c)),
                _ => return None,
            }
        }
        let (v, k) = linear?;
        let sol = s.sub(rest, &eq)?;
        if sol.constant % k != 0 || sol.monos.iter().any(|(_, c)| c % k != 0) {
            return None;
        }
        let sol = Poly {
            constant: sol.constant / k,
            monos: sol.monos.into_iter().map(|(m, c)| (m, c / k)).collect(),
        };
        Some((v, self.term(pool, &sol)?))
    }

    /// The term of a polynomial of closed atoms: `m1 + m2 + ... + c`, each monomial
    /// `k * a1 * a2 ...` (without `k` if it is 1, negated if it is -1).
    fn term(&self, pool: &mut TermPool, p: &Poly) -> Option<TermIdx> {
        let mut sum: Option<TermIdx> = None;
        for (m, c) in &p.monos {
            let mut prod: Option<TermIdx> = None;
            for a in m {
                prod = Some(match prod {
                    None => a.0,
                    Some(x) => self.mk(pool, self.mul?, &[x, a.0])?,
                });
            }
            let mut mono = prod?;
            if *c == -1 {
                mono = self.mk(pool, self.neg?, &[mono])?;
            } else if *c != 1 {
                let k = self.numeral(pool, *c)?;
                mono = self.mk(pool, self.mul?, &[k, mono])?;
            }
            sum = Some(match sum {
                None => mono,
                Some(s) => self.mk(pool, self.add?, &[s, mono])?,
            });
        }
        match sum {
            None => self.numeral(pool, p.constant),
            Some(s) if p.constant == 0 => Some(s),
            Some(s) => {
                let k = self.numeral(pool, p.constant)?;
                self.mk(pool, self.add?, &[s, k])
            }
        }
    }

    /// The number literal of `n`.
    pub(crate) fn numeral(&self, pool: &mut TermPool, n: i128) -> Option<TermIdx> {
        let [lit, end, neg_lit] = self.lit?;
        let digits = self.digits?;
        let mut ds = Vec::new();
        let mut m = n.unsigned_abs();
        loop {
            ds.push((m % 10) as usize);
            m /= 10;
            if m == 0 {
                break;
            }
        }
        // the first digit innermost
        let mut t = self.mk(pool, end, &[])?;
        for &d in ds.iter().rev() {
            t = self.mk(pool, digits[d], &[t])?;
        }
        if n < 0 {
            t = self.mk(pool, neg_lit, &[t])?;
        }
        self.mk(pool, lit, &[t])
    }

    fn mk(&self, pool: &mut TermPool, op: OpDeclId, args: &[TermIdx]) -> Option<TermIdx> {
        pool.mk_inferred(op, &[], args).ok()
    }
}

#[cfg(test)]
mod tests {
    use dale_theory::Theory;

    use super::*;

    fn int() -> (Theory, ArithOps) {
        let th = Theory::load_text(
            "I.dale",
            "\\theory I { \\use std::FOL::*; \\use std::Int::*; \\functions { c -> int; } }",
        )
        .unwrap_or_else(|e| panic!("{e}"));
        let ops = ArithOps::new(&th.triggers);
        (th, ops)
    }

    #[test]
    fn numerals_round_trip() {
        let (mut th, ops) = int();
        for n in [0, 7, 21, -1, -120, 1_000_007] {
            let t = ops.numeral(&mut th.pool, n).unwrap();
            assert_eq!(ops.literal(&th.pool, t), Some(n));
        }
        let t = ops.numeral(&mut th.pool, 21).unwrap();
        assert_eq!(
            th.pool.show_term(th.names(), t).to_string(),
            "Z(_1(_2(num)))"
        );
    }

    #[test]
    fn affine_patterns_are_solved_exactly() {
        let (mut th, ops) = int();
        let c = th.ops_named("c")[0];
        let [add, _, mul, _] = th.triggers.arithmetic[0];
        let pool = &mut th.pool;
        let c = pool.mk_inferred(c, &[], &[]).unwrap();
        // a variable of the context
        let int = pool.sort_of(c);
        let x = pool.mk_var(int, 0).unwrap();
        let two = ops.numeral(pool, 2).unwrap();
        let one = ops.numeral(pool, 1).unwrap();
        let two_x = pool.mk_inferred(mul, &[], &[two, x]).unwrap();
        // 2 * x + 1
        let pat = pool.mk_inferred(add, &[], &[two_x, one]).unwrap();
        let is_var = |p: &TermPool, a: TermIdx| {
            (!p[a].is_closed()).then(|| p[p.op_of(a)].var_index().map(|k| k as u32).ok_or(()))
        };
        let seven = ops.numeral(pool, 7).unwrap();
        let (v, sol) = ops.solve(pool, pat, seven, &is_var).unwrap();
        assert_eq!((v, ops.literal(pool, sol)), (0, Some(3)));
        let eight = ops.numeral(pool, 8).unwrap();
        assert!(ops.solve(pool, pat, eight, &is_var).is_none());
        // 2 * x + 1 = c + 7: x = (c + 6) / 2 is not exact
        let c7 = pool.mk_inferred(add, &[], &[c, seven]).unwrap();
        assert!(ops.solve(pool, pat, c7, &is_var).is_none());
    }
}
