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
