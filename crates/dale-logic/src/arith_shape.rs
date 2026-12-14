//! The shapes of integer terms that KeY's arithmetic strategy tests before it normalises
//! (`ArithTermFeatures`), its orders on monomials and atoms (`MonomialsSmallerThanFeature`,
//! `AtomsSmallerThanFeature`) and its comparison of polynomial values
//! (`PolynomialValuesCmpFeature`).
//!
//! The operators are those of the signature's [`Numerals`](crate::Numerals): the literal `Z`,
//! the negative sign of the digits, the digits, and the addition and multiplication of the
//! `\arithmetic` trigger. Everything else is an *atom* (as in KeY, also `sub`, `neg`, `div`, ...;
//! the normalisation eliminates those first). The tests are syntactic, as KeY's: `Z(_0(num))` is
//! the zero literal, `Z(negLit(...))` a negative one.

use std::cmp::Ordering;

use num_bigint::BigInt;
use num_traits::{One, Zero};

use crate::ids::{OpDeclId, TermIdx};
use crate::numeral::{Monomial, Numerals};
use crate::order::TermOrder;
use crate::pool::TermPool;
use crate::sig::SortPat;

/// How [`TermPool::poly_cmp`] compares the values of two polynomials.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PolyCmp {
    Lt,
    Leq,
    Eq,
}

/// A polynomial as KeY's `Polynomial`: a constant and monomials with pairwise different parts
/// (as multisets) and non-zero coefficients.
#[derive(Clone, Debug)]
struct Poly {
    constant: BigInt,
    parts: Vec<Monomial>,
}

/// `a` and `b` are equal as multisets.
fn same_multiset(a: &[TermIdx], b: &[TermIdx]) -> bool {
    if a.len() != b.len() {
        return false;
    }
    let mut rest = a.to_vec();
    for x in b {
        match rest.iter().position(|y| y == x) {
            Some(i) => {
                rest.swap_remove(i);
            }
            None => return false,
        }
    }
    true
}

impl Poly {
    /// KeY's `Polynomial.addPart`: merged with the monomial of the same parts, dropped if the
    /// coefficient becomes 0.
    fn add_part(&mut self, m: Monomial) {
        if m.coeff.is_zero() {
            return;
        }
        if let Some(i) = self
            .parts
            .iter()
            .position(|p| same_multiset(&p.parts, &m.parts))
        {
            self.parts[i].coeff += m.coeff;
            if self.parts[i].coeff.is_zero() {
                self.parts.remove(i);
            }
        } else {
            self.parts.push(m);
        }
    }

    fn multiply(&mut self, c: &BigInt) {
        if c.is_zero() {
            self.constant = BigInt::zero();
            self.parts.clear();
            return;
        }
        self.constant *= c;
        for p in &mut self.parts {
            p.coeff *= c;
        }
    }

    /// KeY's `Polynomial.sameParts`: the same monomials (parts and coefficients).
    fn same_parts(&self, o: &Poly) -> bool {
        if self.parts.len() != o.parts.len() {
            return false;
        }
        let mut rest: Vec<&Monomial> = self.parts.iter().collect();
        for m in &o.parts {
            match rest
                .iter()
                .position(|p| p.coeff == m.coeff && same_multiset(&p.parts, &m.parts))
            {
                Some(i) => {
                    rest.swap_remove(i);
                }
                None => return false,
            }
        }
        true
    }
}

impl TermPool {
    fn numerals_with(&self) -> Option<&Numerals> {
        self.signature().numerals()
    }

    fn decl_of(&self, t: TermIdx) -> OpDeclId {
        self[self.op_of(t)].decl()
    }

    fn is_decl(&self, t: TermIdx, d: Option<OpDeclId>) -> bool {
        d.is_some_and(|d| self.decl_of(t) == d)
    }

    fn add_decl(&self) -> Option<OpDeclId> {
        self.numerals_with()?.add
    }

    fn mul_decl(&self) -> Option<OpDeclId> {
        self.numerals_with()?.mul
    }

    /// The argument `i` of `t`, if `t` is built by `d`.
    fn arg_if(&self, t: TermIdx, d: Option<OpDeclId>, i: usize) -> Option<TermIdx> {
        if self.is_decl(t, d) {
            self.subs_of(t).get(i).copied()
        } else {
            None
        }
    }

    /// `t` is an integer: it has the sort of the number literals.
    pub fn is_int(&self, t: TermIdx) -> bool {
        self.numerals_with().is_some_and(|n| {
            matches!(&self.signature().op_decl(n.lit).result, SortPat::Inst { decl, .. }
                if *decl == self[self.sort_of(t)].decl())
        })
    }

    /// The summands of `t` that are not literals, from the right: the right argument of every
    /// `add` of the left spine, then the last left argument (KeY's `MonomialIterator` in
    /// `LiteralsSmallerThanFeature`).
    pub fn summands_from_right(&self, mut t: TermIdx) -> Vec<TermIdx> {
        let add = self.add_decl();
        let mut out = Vec::new();
        loop {
            let (m, rest) = match *self.subs_of(t) {
                [l, r] if self.is_decl(t, add) => (r, Some(l)),
                _ => (t, None),
            };
            if !self.is_int_literal(m) {
                out.push(m);
            }
            match rest {
                Some(l) => t = l,
                None => return out,
            }
        }
    }

    /// A number literal (KeY's `literal`: built by `Z`).
    pub fn is_int_literal(&self, t: TermIdx) -> bool {
        self.is_decl(t, self.numerals_with().map(|n| n.lit))
    }

    /// A negative literal (`Z(negLit(...))`, KeY's `negLiteral`).
    pub fn is_neg_literal(&self, t: TermIdx) -> bool {
        let Some(n) = self.numerals_with() else {
            return false;
        };
        self.arg_if(t, Some(n.lit), 0)
            .is_some_and(|d| self.decl_of(d) == n.neg)
    }

    /// The literal `digit` (`Z(_<digit>(num))`, KeY's `zeroLiteral` and `oneLiteral`).
    pub fn is_digit_literal(&self, t: TermIdx, digit: usize) -> bool {
        let Some(n) = self.numerals_with() else {
            return false;
        };
        self.arg_if(t, Some(n.lit), 0)
            .and_then(|d| self.arg_if(d, Some(n.digits[digit]), 0))
            .is_some_and(|e| self.decl_of(e) == n.end)
    }

    /// An atom of a polynomial: neither a sum nor a product (KeY's `atom`).
    pub fn is_int_atom(&self, t: TermIdx) -> bool {
        !self.is_decl(t, self.add_decl()) && !self.is_decl(t, self.mul_decl())
    }

    /// Whether `t` has a subterm that is a product of two terms that are no literals (the
    /// opposite of KeY's `notContainsProduct`).
    pub fn contains_product(&self, t: TermIdx) -> bool {
        let Some(mul) = self.mul_decl() else {
            return false;
        };
        let mut stack = vec![t];
        while let Some(t) = stack.pop() {
            let subs = self.subs_of(t);
            if self.decl_of(t) == mul && !subs.iter().any(|&s| self.is_int_literal(s)) {
                return true;
            }
            stack.extend(subs.iter().copied());
        }
        false
    }

    /// A monomial in KeY's normal form (`monomial`): an atom, or a left-nested product of atoms
    /// that are no literals, times one last atom (the coefficient, if it is a literal).
    pub fn is_monomial(&self, t: TermIdx) -> bool {
        let mul = self.mul_decl();
        if self.is_int_atom(t) {
            return true;
        }
        let (Some(l), Some(r)) = (self.arg_if(t, mul, 0), self.arg_if(t, mul, 1)) else {
            return false;
        };
        self.is_int_atom(r) && self.monomial_prefix(l)
    }

    /// KeY's `rec(mulF, or(opSub(mul, any(), not(mulF)), add(not(addF), not(literal))))`.
    fn monomial_prefix(&self, t: TermIdx) -> bool {
        let mul = self.mul_decl();
        if self.is_decl(t, mul) {
            let [a, b] = *self.subs_of(t) else {
                return false;
            };
            !self.is_decl(b, mul) && self.monomial_prefix(a) && self.monomial_prefix(b)
        } else {
            !self.is_decl(t, self.add_decl()) && !self.is_int_literal(t)
        }
    }

    /// A polynomial in KeY's normal form (`polynomial`): a left-nested sum of monomials.
    pub fn is_polynomial(&self, t: TermIdx) -> bool {
        let add = self.add_decl();
        if self.is_decl(t, add) {
            let [a, b] = *self.subs_of(t) else {
                return false;
            };
            !self.is_decl(b, add) && self.is_polynomial(a) && self.is_polynomial(b)
        } else {
            self.is_monomial(t)
        }
    }

    /// `t` as KeY's `JPolynomial.create` reads it: summands (below the addition) that are
    /// literals add to the constant, the others are monomials ([`TermPool::monomial`]).
    fn polynomial(&self, t: TermIdx) -> Option<Poly> {
        let add = self.add_decl();
        let mut p = Poly {
            constant: BigInt::zero(),
            parts: Vec::new(),
        };
        let mut todo = vec![t];
        while let Some(u) = todo.pop() {
            if self.is_decl(u, add) {
                let [a, b] = *self.subs_of(u) else {
                    return None;
                };
                todo.push(b);
                todo.push(a);
            } else if self.is_int_literal(u) {
                p.constant += self.literal_value(u)?;
            } else {
                p.add_part(self.monomial(u)?);
            }
        }
        Some(p)
    }

    /// KeY's `PolynomialValuesCmpFeature` with coefficients and an offset: whether `ka * a`
    /// compares as `cmp` to `kb * b + off`, i.e. both have the same monomials and the constants
    /// compare so. `None` if the terms cannot be read.
    pub fn poly_cmp(
        &self,
        cmp: PolyCmp,
        a: TermIdx,
        ka: &BigInt,
        b: TermIdx,
        kb: &BigInt,
        off: &BigInt,
    ) -> Option<bool> {
        let mut pa = self.polynomial(a)?;
        let mut pb = self.polynomial(b)?;
        if !ka.is_one() {
            pa.multiply(ka);
        }
        if !kb.is_one() {
            pb.multiply(kb);
        }
        pb.constant += off;
        if !pa.same_parts(&pb) {
            return Some(false);
        }
        let o = pa.constant.cmp(&pb.constant);
        Some(match cmp {
            PolyCmp::Lt => o == Ordering::Less,
            PolyCmp::Leq => o != Ordering::Greater,
            PolyCmp::Eq => o == Ordering::Equal,
        })
    }

    /// The factors of a product (below the multiplication), from the left (KeY's
    /// `AtomCollector`, whose list is the reverse).
    fn mul_atoms(&self, t: TermIdx, out: &mut Vec<TermIdx>) {
        let mul = self.mul_decl();
        if self.is_decl(t, mul) {
            for &s in self.subs_of(t) {
                self.mul_atoms(s, out);
            }
        } else {
            out.push(t);
        }
    }

    /// KeY's `MonomialsSmallerThanFeature.degree`: the products in `t` (at any depth) of which
    /// no argument is a literal.
    fn mul_degree(&self, t: TermIdx) -> usize {
        let mul = self.mul_decl();
        let mut n = 0;
        if self.is_decl(t, mul) && self.subs_of(t).iter().all(|&s| !self.is_int_literal(s)) {
            n += 1;
        }
        n + self
            .subs_of(t)
            .iter()
            .map(|&s| self.mul_degree(s))
            .sum::<usize>()
    }
}

impl TermOrder {
    /// `a` is smaller than every element of `bs`, and `bs` is not empty (KeY's
    /// `SmallerThanFeature.lessThan` on lists), for each `a` of `as_`.
    fn all_less(
        as_: &[TermIdx],
        bs: &[TermIdx],
        mut less: impl FnMut(TermIdx, TermIdx) -> bool,
    ) -> bool {
        !bs.is_empty() && as_.iter().all(|&a| bs.iter().all(|&b| less(a, b)))
    }

    /// KeY's `AtomsSmallerThanFeature`: each atom (factor) of the monomial `a` is smaller than
    /// all atoms of `b`. Literals are smaller than other atoms; then definitional Skolem
    /// constants, the newest smallest; then the term order.
    pub fn atoms_smaller_than(&self, pool: &TermPool, a: TermIdx, b: TermIdx) -> bool {
        let (mut xs, mut ys) = (Vec::new(), Vec::new());
        pool.mul_atoms(a, &mut xs);
        pool.mul_atoms(b, &mut ys);
        Self::all_less(&xs, &ys, |x, y| {
            match (pool.is_int_literal(x), pool.is_int_literal(y)) {
                (true, false) => return true,
                (false, true) => return false,
                (true, true) => return self.less(pool, x, y),
                (false, false) => {}
            }
            match self.def_skolem_cmp(pool, x, y) {
                Ordering::Less => true,
                Ordering::Greater => false,
                Ordering::Equal => self.less(pool, x, y),
            }
        })
    }

    /// KeY's `MonomialsSmallerThanFeature`: each monomial of the polynomial `a` is smaller than
    /// all monomials of `b` (literal summands left out, coefficients stripped). Monomials are
    /// graded by their degree; of equal degree 0 a definitional Skolem constant is smaller (the
    /// newest smallest); of equal positive degree the one with more atoms is smaller, then the
    /// atoms are compared by definitional Skolem constants from the last; then the term order.
    pub fn monomials_smaller_than(&self, pool: &TermPool, a: TermIdx, b: TermIdx) -> bool {
        let (xs, ys) = (self.monomials_of(pool, a), self.monomials_of(pool, b));
        Self::all_less(&xs, &ys, |x, y| self.monomial_less(pool, x, y))
    }

    fn monomials_of(&self, pool: &TermPool, t: TermIdx) -> Vec<TermIdx> {
        let add = pool.add_decl();
        let mul = pool.mul_decl();
        let mut out = Vec::new();
        let mut todo = vec![t];
        while let Some(u) = todo.pop() {
            if pool.is_decl(u, add) {
                todo.extend(pool.subs_of(u).iter().rev());
            } else if !pool.is_int_literal(u) {
                // a coefficient on the right is left out (KeY's `stripOffLiteral`)
                match pool.arg_if(u, mul, 1) {
                    Some(c) if pool.is_int_literal(c) => out.push(pool.subs_of(u)[0]),
                    _ => out.push(u),
                }
            }
        }
        out
    }

    fn monomial_less(&self, pool: &TermPool, x: TermIdx, y: TermIdx) -> bool {
        let (dx, dy) = (pool.mul_degree(x), pool.mul_degree(y));
        if dx != dy {
            return dx < dy;
        }
        if dx == 0 {
            match self.def_skolem_cmp(pool, x, y) {
                Ordering::Less => return true,
                Ordering::Greater => return false,
                Ordering::Equal => {}
            }
        } else {
            let (mut ax, mut ay) = (Vec::new(), Vec::new());
            pool.mul_atoms(x, &mut ax);
            pool.mul_atoms(y, &mut ay);
            if ax.len() != ay.len() {
                // more atoms is smaller, as in KeY
                return ax.len() > ay.len();
            }
            // KeY's lists are the atoms from the last
            for (&p, &q) in ax.iter().rev().zip(ay.iter().rev()) {
                match self.def_skolem_cmp(pool, p, q) {
                    Ordering::Less => return true,
                    Ordering::Greater => return false,
                    Ordering::Equal => {}
                }
            }
        }
        self.less(pool, x, y)
    }
}

/// How [`TermPool::divide_polynomial`] rounds the coefficients.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Rounding {
    /// Towards negative infinity (KeY's `DividePolynomialsProjection.createRoundingDown`).
    Down,
    /// Towards positive infinity (`createRoundingUp`).
    Up,
    /// To the smallest remainder in KeY's reduction order (`MonomialColumnOp`).
    MinRemainder,
}

/// `a / d` rounded towards negative infinity; `d` must not be 0.
fn floor_div(a: &BigInt, d: &BigInt) -> BigInt {
    num_integer::Integer::div_floor(a, d)
}

impl TermPool {
    /// KeY's `CoeffGcdProjection`: the literal of the gcd of the coefficient of the monomial
    /// `mono` and the coefficients of the monomials of the polynomial `poly` (not its constant).
    pub fn coeff_gcd(&mut self, mono: TermIdx, poly: TermIdx) -> Option<TermIdx> {
        let m = self.monomial(mono)?;
        let p = self.polynomial(poly)?;
        let mut g = m.coeff;
        for part in &p.parts {
            g = num_integer::Integer::gcd(&g, &part.coeff);
        }
        self.mk_literal(&num_traits::Signed::abs(&g)).ok()
    }

    /// The polynomial `poly` with each summand's coefficient divided by the literal `d`, rounded
    /// as `r` (KeY's `AbstractDividePolynomialsProjection`: the sums are kept, each summand is
    /// read as a monomial). `None` if `d` is no literal or 0.
    pub fn divide_polynomial(&mut self, d: TermIdx, poly: TermIdx, r: Rounding) -> Option<TermIdx> {
        let d = self.literal_value(d)?;
        if d.is_zero() {
            return None;
        }
        self.divide_poly_by(&d, poly, r)
    }

    fn divide_poly_by(&mut self, d: &BigInt, poly: TermIdx, r: Rounding) -> Option<TermIdx> {
        let add = self.add_decl();
        if self.is_decl(poly, add) {
            let [a, b] = *self.subs_of(poly) else {
                return None;
            };
            let op = self.op_of(poly);
            let a = self.divide_poly_by(d, a, r)?;
            let b = self.divide_poly_by(d, b, r)?;
            return self.mk(op, &[a, b]).ok();
        }
        let mut m = self.monomial(poly)?;
        m.coeff = match r {
            Rounding::Down => floor_div(&m.coeff, d),
            Rounding::Up => -floor_div(&-&m.coeff, d),
            Rounding::MinRemainder => crate::numeral::divide_min_rem(&m.coeff, d),
        };
        self.mk_monomial(&m).ok()
    }

    /// KeY's `ReduceMonomialsProjection`: the monomial `dividend` divided by `divisor` (the
    /// parts of `divisor` removed, the coefficients divided with the smallest remainder).
    pub fn reduce_monomials(&mut self, dividend: TermIdx, divisor: TermIdx) -> Option<TermIdx> {
        let a = self.monomial(dividend)?;
        let b = self.monomial(divisor)?;
        self.mk_monomial(&a.reduce(&b)).ok()
    }
}

/// A polynomial of the ideal of some equations and a monomial `target`: `poly = cofactor *
/// target` modulo the equations (KeY's `CofactorItem`).
#[derive(Clone)]
struct Cofactor<P> {
    poly: P,
    cofactor: Poly,
}

impl Monomial {
    /// `self` divides `m` without remainder (KeY's `Monomial.divides`).
    fn divides(&self, m: &Monomial) -> bool {
        if m.coeff.is_zero() {
            return true;
        }
        if self.coeff.is_zero() || !(&m.coeff % &self.coeff).is_zero() {
            return false;
        }
        let mut rest = m.parts.clone();
        self.parts
            .iter()
            .all(|p| match rest.iter().position(|q| q == p) {
                Some(i) => {
                    rest.swap_remove(i);
                    true
                }
                None => false,
            })
    }

    fn times(&self, m: &Monomial) -> Monomial {
        Monomial {
            parts: self.parts.iter().chain(&m.parts).copied().collect(),
            coeff: &self.coeff * &m.coeff,
        }
    }
}

impl Poly {
    fn constant(c: BigInt) -> Poly {
        Poly {
            constant: c,
            parts: Vec::new(),
        }
    }

    fn is_zero(&self) -> bool {
        self.constant.is_zero() && self.parts.is_empty()
    }

    /// Adds a monomial that may be a constant.
    fn add_monomial(&mut self, m: Monomial) {
        if m.parts.is_empty() {
            self.constant += m.coeff;
        } else {
            self.add_part(m);
        }
    }

    fn add(&mut self, o: &Poly) {
        self.constant += &o.constant;
        for p in &o.parts {
            self.add_part(p.clone());
        }
    }

    fn times(&self, m: &Monomial) -> Poly {
        let mut res = Poly::constant(BigInt::zero());
        res.add_monomial(Monomial {
            parts: m.parts.clone(),
            coeff: &self.constant * &m.coeff,
        });
        for p in &self.parts {
            res.add_monomial(p.times(m));
        }
        res
    }

    /// The only monomial of the polynomial, if it has just one.
    fn single(&self) -> Option<Monomial> {
        match &self.parts[..] {
            [m] if self.constant.is_zero() => Some(m.clone()),
            [] if !self.constant.is_zero() => Some(Monomial {
                parts: Vec::new(),
                coeff: self.constant.clone(),
            }),
            _ => None,
        }
    }
}

/// KeY's `MultiplesModEquationsGenerator`: polynomials `x` with `x * target = source` modulo the
/// equations `p = 0` for `p` in `eqs`, by a simplified Gröbner basis computation that only reduces
/// with single monomials (after J. Harrison, "Automating elementary number-theoretic proofs using
/// Gröbner bases", 2007). Never zero.
fn multiples_mod_equations(source: &Monomial, target: &Monomial, eqs: &[Poly]) -> Vec<Poly> {
    if target.divides(source) {
        let mut q = Poly::constant(BigInt::zero());
        q.add_monomial(source.reduce(target));
        return if q.is_zero() { Vec::new() } else { vec![q] };
    }
    let mut res = Vec::new();
    let mut monos = vec![Cofactor {
        poly: target.clone(),
        cofactor: Poly::constant(BigInt::one()),
    }];
    let mut polys = eqs.to_vec();
    loop {
        let before = polys.len();
        polys.retain(|p| {
            let mut cur = Cofactor {
                poly: p.clone(),
                cofactor: Poly::constant(BigInt::zero()),
            };
            for m in &monos {
                for part in cur.poly.parts.clone() {
                    if m.poly.divides(&part) {
                        let mut c = part.reduce(&m.poly);
                        c.coeff = -c.coeff;
                        cur.poly.add_monomial(m.poly.times(&c));
                        cur.cofactor.add(&m.cofactor.times(&c));
                    }
                }
                if let Some(mono) = cur.poly.single() {
                    if mono.divides(source) {
                        let q = cur.cofactor.times(&source.reduce(&mono));
                        if !q.is_zero() {
                            res.push(q);
                        }
                    }
                    monos.push(Cofactor {
                        poly: mono,
                        cofactor: cur.cofactor,
                    });
                    return false;
                }
            }
            true
        });
        if polys.len() == before {
            break;
        }
    }
    // KeY prepends
    res.reverse();
    res
}

/// The solutions of an (in)equation `x^n REL l` in `x`, as linear (in)equations (see
/// [`TermPool::root_solutions`]).
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Roots {
    /// `x = r`
    Eq(BigInt),
    /// `x <= r`
    Leq(BigInt),
    /// `x >= r`
    Geq(BigInt),
    /// `-r <= x <= r`
    Within(BigInt),
    /// `x <= -r` or `x >= r`
    Outside(BigInt),
    /// `x = r` or `x = -r`, for `r > 0`
    PlusMinus(BigInt),
}

/// The largest `r` with `r^n <= v`; `None` if there is none (`v < 0` and `n` even).
fn floor_root(v: &BigInt, n: u32) -> Option<BigInt> {
    if v.sign() != num_bigint::Sign::Minus {
        return Some(v.nth_root(n));
    }
    if n.is_multiple_of(2) {
        return None;
    }
    // rounded towards 0
    let r = v.nth_root(n);
    Some(if &r.pow(n) > v { r - 1 } else { r })
}

/// The operators [`TermPool::root_bounds`] reads and builds formulas with.
#[derive(Clone, Copy, Debug)]
pub struct RootOps {
    pub eq: OpDeclId,
    pub leq: OpDeclId,
    pub geq: OpDeclId,
    pub and: OpDeclId,
    pub or: OpDeclId,
}

impl TermPool {
    /// `x` and the solutions of the formula `f`, if it is `x^n = l`, `x^n <= l` or `x^n >= l` with
    /// `n > 1`, `x` no literal and `l` a literal, and it has solutions but not every number is one
    /// (KeY's `RootsGenerator`). Without `geq`, only `x^n = l` and `x^n <= l`.
    pub fn root_solutions(
        &self,
        f: TermIdx,
        eq: OpDeclId,
        leq: OpDeclId,
        geq: Option<OpDeclId>,
    ) -> Option<(TermIdx, Roots)> {
        let &[lhs, rhs] = self.subs_of(f) else {
            return None;
        };
        let l = self.literal_value(rhs)?;
        let m = self.monomial(lhs)?;
        let x = *m.parts.first()?;
        if m.coeff != BigInt::from(1) || m.parts.len() < 2 || m.parts.iter().any(|&p| p != x) {
            return None;
        }
        let n = m.parts.len() as u32;
        let even = n.is_multiple_of(2);
        let zero = BigInt::from(0);
        let op = self[self.op_of(f)].decl();
        let roots = if op == eq {
            let r = floor_root(&l, n)?;
            if r.pow(n) != l {
                return None;
            }
            if even && r != zero {
                Roots::PlusMinus(r)
            } else {
                Roots::Eq(r)
            }
        } else if op == leq {
            let r = floor_root(&l, n)?;
            match even {
                true if l == zero => Roots::Eq(r),
                true => Roots::Within(r),
                false => Roots::Leq(r),
            }
        } else if geq == Some(op) {
            if even && l <= zero {
                return None;
            }
            let r = floor_root(&l, n)?;
            let r = if r.pow(n) < l { r + 1 } else { r };
            if even {
                Roots::Outside(r)
            } else {
                Roots::Geq(r)
            }
        } else {
            return None;
        };
        Some((x, roots))
    }

    /// The formula of the [solutions](Self::root_solutions) of `f`. For `x = r` or `x = -r`, it is
    /// KeY's formula of the numbers that are *no* solutions: one branch of a cut with it
    /// contradicts `f`, the other splits into the two solutions.
    pub fn root_bounds(&mut self, f: TermIdx, ops: RootOps) -> Option<TermIdx> {
        let (x, roots) = self.root_solutions(f, ops.eq, ops.leq, Some(ops.geq))?;
        let leq = |p: &mut Self, r: BigInt| p.mk_relation(ops.leq, x, &r);
        let geq = |p: &mut Self, r: BigInt| p.mk_relation(ops.geq, x, &r);
        match roots {
            Roots::Eq(r) => {
                let r = self.mk_literal(&r).ok()?;
                self.mk_plain(ops.eq, x, r)
            }
            Roots::Leq(r) => leq(self, r),
            Roots::Geq(r) => geq(self, r),
            Roots::Within(r) => {
                let (a, b) = (geq(self, -&r)?, leq(self, r)?);
                self.mk_plain(ops.and, a, b)
            }
            Roots::Outside(r) => {
                let (a, b) = (leq(self, -&r)?, geq(self, r)?);
                self.mk_plain(ops.or, a, b)
            }
            Roots::PlusMinus(r) => {
                let (a, b) = (leq(self, -&r - 1)?, geq(self, &r + 1)?);
                let outside = self.mk_plain(ops.or, a, b)?;
                let (a, b) = (geq(self, -&r + 1)?, leq(self, r - 1)?);
                let between = self.mk_plain(ops.and, a, b)?;
                self.mk_plain(ops.or, outside, between)
            }
        }
    }

    fn mk_relation(&mut self, op: OpDeclId, x: TermIdx, r: &BigInt) -> Option<TermIdx> {
        let r = self.mk_literal(r).ok()?;
        self.mk_plain(op, x, r)
    }

    /// `op(a, b)` for an operator without parameters.
    pub fn mk_plain(&mut self, op: OpDeclId, a: TermIdx, b: TermIdx) -> Option<TermIdx> {
        let op = self.mk_op(op, &[], &[]).ok()?;
        self.mk(op, &[a, b]).ok()
    }

    /// The term of a polynomial, as KeY's `JPolynomial.toTerm`: the constant (unless 0) plus the
    /// sum of the monomials.
    fn mk_polynomial(&mut self, p: &Poly) -> Option<TermIdx> {
        let add = self.add_decl()?;
        let add = self.mk_op(add, &[], &[]).ok()?;
        let mut sum = None;
        for m in &p.parts {
            let m = self.mk_monomial(m).ok()?;
            sum = Some(match sum {
                None => m,
                Some(s) => self.mk(add, &[s, m]).ok()?,
            });
        }
        match sum {
            Some(s) if p.constant.is_zero() => Some(s),
            Some(s) => {
                let c = self.mk_literal(&p.constant).ok()?;
                self.mk(add, &[c, s]).ok()
            }
            None => self.mk_literal(&p.constant).ok(),
        }
    }

    fn occurs_in(&self, t: TermIdx, u: TermIdx) -> bool {
        t == u || self.subs_of(u).iter().any(|&s| self.occurs_in(t, s))
    }

    /// The `q` that the next step of the polynomial division `num / denom` pulls out (KeY's
    /// `setupDivModDivision`), so that `num - q * denom` is simpler than `num`:
    /// * the quotient of the first summand of `num`, from the right, that the leading monomial of
    ///   `denom` (its last summand) [reduces](Monomial::reducible_by), or
    /// * if there is none and `denom` is no sum, a `q` with `q * denom` equal to a summand of
    ///   `num` modulo the equations `eqs` (pairs of sides). `avoid`, the term divided, must not
    ///   occur in `q`.
    pub fn poly_div_coeff(
        &mut self,
        num: TermIdx,
        denom: TermIdx,
        eqs: &[(TermIdx, TermIdx)],
        avoid: Option<TermIdx>,
    ) -> Option<TermIdx> {
        if self.is_int_literal(num) && self.is_int_literal(denom) {
            return None;
        }
        let add = self.add_decl();
        let lead = self.arg_if(denom, add, 1);
        let target = self.monomial(lead.unwrap_or(denom))?;
        let mut summands = Vec::new();
        let mut t = num;
        let mut todo = Vec::new();
        loop {
            if self.is_decl(t, add) {
                let [a, b] = *self.subs_of(t) else {
                    return None;
                };
                todo.push(a);
                t = b;
                continue;
            }
            summands.push(self.monomial(t)?);
            match todo.pop() {
                Some(u) => t = u,
                None => break,
            }
        }
        if let Some(m) = summands.iter().find(|m| m.reducible_by(&target)) {
            return self.mk_monomial(&m.reduce(&target)).ok();
        }
        if lead.is_some() || target.coeff.is_zero() {
            return None;
        }
        let sort = self.sort_of(num);
        let minus_one = -BigInt::one();
        let mut polys = Vec::new();
        for &(l, r) in eqs {
            if self.sort_of(l) == sort && self.sort_of(r) == sort {
                let mut p = self.polynomial(l)?;
                let mut q = self.polynomial(r)?;
                q.multiply(&minus_one);
                p.add(&q);
                polys.push(p);
            }
        }
        for m in &summands {
            for q in multiples_mod_equations(m, &target, &polys) {
                let q = self.mk_polynomial(&q)?;
                if !avoid.is_some_and(|f| self.occurs_in(f, q)) {
                    return Some(q);
                }
            }
        }
        None
    }

    /// `d` is a multiple of `m`, both literals (KeY's `PolynomialValuesCmpFeature.divides`).
    pub fn is_literal_multiple(&self, d: TermIdx, m: TermIdx) -> bool {
        match (self.literal_value(d), self.literal_value(m)) {
            (Some(d), Some(m)) => d.is_zero() || (!m.is_zero() && (d % m).is_zero()),
            _ => false,
        }
    }

    /// `t` is built by the addition or the multiplication.
    pub fn is_sum_or_product(&self, t: TermIdx) -> bool {
        self.is_decl(t, self.add_decl()) || self.is_decl(t, self.mul_decl())
    }
}
