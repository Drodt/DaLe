//! Number literals and the operators that rule templates evaluate on them (KeY's `#add`,
//! `#less`, ...).
//!
//! The crate knows no number operators by name: a theory says which of its operators build
//! literals ([`Numerals`], set on the [`Signature`](crate::Signature) by the loader), and marks
//! operators as evaluated (`\eval(add) ...`, [`crate::OpKind::Eval`]).
//!
//! A literal is read as in KeY: `lit(_2(_1(end)))` is 12 (the outermost digit is the last one),
//! `lit(neg(_1(end)))` is -1. Values are arbitrary-precision integers ([`BigInt`]), so literals of
//! any size can be computed with.
//!
//! An evaluated operator is replaced by its value when a template builds it
//! ([`TermPool::eval_op`](crate::TermPool::eval_op)): by a literal, or for a comparison by the
//! truth constants. The matcher only accepts matches for which every evaluated operator of the
//! rule's templates can be evaluated (both arguments literals, no division by zero, a
//! non-negative exponent of bounded size), so that applying a match never fails.
//!
//! The monomial operators (KeY's `#divideMonomials`, `#divideLCRMonomials`) take any terms: a
//! term is read as a [`Monomial`], a product (by the multiplication of [`Numerals::mul`]) of a
//! coefficient (the product of its literals) and its other factors.

use num_bigint::BigInt;
use num_traits::{Signed, ToPrimitive, Zero};

use crate::error::LogicError;
use crate::ids::{OpDeclId, TermIdx};
use crate::pool::TermPool;
use crate::sig::OpKind;

/// The operators that build number literals, and the truth constants comparisons evaluate to.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Numerals {
    /// The literal (`Z(numbers) -> int`).
    pub lit: OpDeclId,
    /// The end of the digits (`num -> numbers`, KeY's `#`).
    pub end: OpDeclId,
    /// The negation of the digits (`negLit(numbers) -> numbers`).
    pub neg: OpDeclId,
    /// The digits `0` to `9` (`_0(numbers) -> numbers`, ...).
    pub digits: [OpDeclId; 10],
    /// `true` and `false`, if declared: needed by the comparison operators.
    pub truth: Option<[OpDeclId; 2]>,
    /// The multiplication (`mul(int, int) -> int`), if declared: needed by the monomial
    /// operators.
    pub mul: Option<OpDeclId>,
    /// The addition (`add(int, int) -> int`), if declared: needed by the polynomial features
    /// ([`crate::arith_shape`]).
    pub add: Option<OpDeclId>,
}

/// What an evaluated operator computes ([`crate::OpKind::Eval`]). The arithmetic
/// ones give a literal, the comparisons a truth constant.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum EvalOp {
    Add,
    Sub,
    Mul,
    /// Division rounding so that the remainder is not negative (KeY's `#div`, the `div` axiom);
    /// not evaluable for a zero divisor.
    Div,
    /// Not evaluable for a negative exponent (as KeY's `#pow`) or a result that would be too
    /// large ([`MAX_POW_BITS`]).
    Pow,
    Lt,
    Gt,
    Leq,
    Geq,
    Eq,
    /// `a / b` for monomials `a`, `b` (KeY's `#divideMonomials`): the factors of `a` without
    /// those of `b` (as multisets), times the quotient of the coefficients rounded to the
    /// smallest remainder ([`divide_min_rem`]); 0 if a coefficient is 0.
    DivideMonomials,
    /// For monomials `a`, `b` (KeY's `#divideLCRMonomials`): the least common reducible of
    /// `a` and `b` divided by `b`, i.e. the factors of `a` without those of `b`, times
    /// `coeff(a) / gcd(coeff(a), coeff(b))`. Not evaluable if a coefficient is 0.
    DivideLcrMonomials,
}

/// The largest number of bits [`EvalOp::Pow`] computes a result of.
pub const MAX_POW_BITS: u64 = 1 << 20;

/// The value of an evaluated operator.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Value {
    Int(BigInt),
    Bool(bool),
}

impl EvalOp {
    pub const ALL: [EvalOp; 12] = [
        EvalOp::Add,
        EvalOp::Sub,
        EvalOp::Mul,
        EvalOp::Div,
        EvalOp::Pow,
        EvalOp::Lt,
        EvalOp::Gt,
        EvalOp::Leq,
        EvalOp::Geq,
        EvalOp::Eq,
        EvalOp::DivideMonomials,
        EvalOp::DivideLcrMonomials,
    ];

    /// The name used in `\eval(name)`.
    pub fn name(self) -> &'static str {
        match self {
            EvalOp::Add => "add",
            EvalOp::Sub => "sub",
            EvalOp::Mul => "mul",
            EvalOp::Div => "div",
            EvalOp::Pow => "pow",
            EvalOp::Lt => "lt",
            EvalOp::Gt => "gt",
            EvalOp::Leq => "leq",
            EvalOp::Geq => "geq",
            EvalOp::Eq => "eq",
            EvalOp::DivideMonomials => "divideMonomials",
            EvalOp::DivideLcrMonomials => "divideLCRMonomials",
        }
    }

    pub fn from_name(name: &str) -> Option<EvalOp> {
        EvalOp::ALL.into_iter().find(|o| o.name() == name)
    }

    /// Whether the operator compares (its value is a truth constant).
    pub fn is_comparison(self) -> bool {
        matches!(
            self,
            EvalOp::Lt | EvalOp::Gt | EvalOp::Leq | EvalOp::Geq | EvalOp::Eq
        )
    }

    /// Whether the operator works on monomials (any terms) rather than on literals.
    pub fn is_monomial(self) -> bool {
        matches!(self, EvalOp::DivideMonomials | EvalOp::DivideLcrMonomials)
    }

    /// The value for the literal arguments `a` and `b`, if the operator is defined there
    /// (`None` for the [monomial](Self::is_monomial) operators).
    pub fn apply(self, a: &BigInt, b: &BigInt) -> Option<Value> {
        Some(match self {
            EvalOp::Add => Value::Int(a + b),
            EvalOp::Sub => Value::Int(a - b),
            EvalOp::Mul => Value::Int(a * b),
            EvalOp::Div => Value::Int(div_euclid(a, b)?),
            EvalOp::Pow => Value::Int(pow(a, b)?),
            EvalOp::Lt => Value::Bool(a < b),
            EvalOp::Gt => Value::Bool(a > b),
            EvalOp::Leq => Value::Bool(a <= b),
            EvalOp::Geq => Value::Bool(a >= b),
            EvalOp::Eq => Value::Bool(a == b),
            EvalOp::DivideMonomials | EvalOp::DivideLcrMonomials => return None,
        })
    }
}

/// `a / b` rounded such that `a - (a / b) * b` is in `[0, |b|)`; `None` for `b = 0`.
pub fn div_euclid(a: &BigInt, b: &BigInt) -> Option<BigInt> {
    if b.is_zero() {
        return None;
    }
    // truncating division, then adjusted when the remainder is negative
    let mut q = a / b;
    let r = a - &q * b;
    if r.is_negative() {
        if b.is_positive() {
            q -= 1;
        } else {
            q += 1;
        }
    }
    Some(q)
}

/// `a` to the power `e`; `None` for a negative `e` or a result above [`MAX_POW_BITS`] bits.
pub fn pow(a: &BigInt, e: &BigInt) -> Option<BigInt> {
    if e.is_negative() {
        return None;
    }
    let mag = a.abs();
    if mag <= BigInt::from(1) {
        // 0, 1 and -1 stay small for any exponent
        let e_even = (e % 2u32).is_zero();
        return Some(if e.is_zero() {
            BigInt::from(1)
        } else if a.is_negative() && !e_even {
            BigInt::from(-1)
        } else {
            mag
        });
    }
    let e = e.to_u64()?;
    // the result has more than (bits(a) - 1) * e bits
    if (mag.bits() - 1).checked_mul(e)? > MAX_POW_BITS {
        return None;
    }
    Some(num_traits::pow::Pow::pow(a, e))
}

/// KeY's order on integers for reductions: by absolute value, a positive number below the
/// negative one of the same absolute value.
fn compare_red(a: &BigInt, b: &BigInt) -> std::cmp::Ordering {
    a.abs().cmp(&b.abs()).then(b.sign().cmp(&a.sign()))
}

/// `a / c` rounded such that the remainder is smallest in KeY's reduction order (by absolute
/// value, positive before negative), as KeY's `Monomial.divide`. `c` must not be 0.
pub fn divide_min_rem(a: &BigInt, c: &BigInt) -> BigInt {
    use std::cmp::Ordering::Less;
    let mut q = a / c;
    let mut r = a - &q * c;
    loop {
        let r1 = &r - c;
        if compare_red(&r1, &r) == Less {
            q += 1;
            r = r1;
            continue;
        }
        let r2 = &r + c;
        if compare_red(&r2, &r) == Less {
            q -= 1;
            r = r2;
            continue;
        }
        return q;
    }
}

/// A monomial: `coeff` times the product of `parts` (in KeY's order: the last factor first).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Monomial {
    pub parts: Vec<TermIdx>,
    pub coeff: BigInt,
}

impl Monomial {
    /// `a` without the elements of `b`, as multisets (KeY's `Monomial.difference`).
    fn difference(a: &[TermIdx], b: &[TermIdx]) -> Vec<TermIdx> {
        let mut res = a.to_vec();
        for x in b {
            if res.is_empty() {
                break;
            }
            if let Some(i) = res.iter().position(|y| y == x) {
                res.remove(i);
            }
        }
        res
    }

    /// `self / by` ([`EvalOp::DivideMonomials`]; KeY's `by.reduce(self)`).
    pub fn reduce(&self, by: &Monomial) -> Monomial {
        if self.coeff.is_zero() || by.coeff.is_zero() {
            return Monomial {
                parts: Vec::new(),
                coeff: BigInt::zero(),
            };
        }
        Monomial {
            parts: Self::difference(&self.parts, &by.parts),
            coeff: divide_min_rem(&self.coeff, &by.coeff),
        }
    }

    /// `self` can be made smaller (KeY's reduction order on the coefficient) by subtracting a
    /// multiple of `by`: `by`'s parts are among `self`'s, and the coefficient can be reduced
    /// (KeY's `by.reducible(self)`).
    pub fn reducible_by(&self, by: &Monomial) -> bool {
        use std::cmp::Ordering::Less;
        let (a, c) = (&self.coeff, &by.coeff);
        if compare_red(&(a + c), a) != Less && compare_red(&(a - c), a) != Less {
            return false;
        }
        Self::difference(&by.parts, &self.parts).is_empty()
    }

    /// `self` and `m` have no part in common (KeY's `variablesAreCoprime`).
    pub fn coprime(&self, m: &Monomial) -> bool {
        Self::difference(&self.parts, &m.parts).len() == self.parts.len()
    }

    /// The parts of the product `a * b` are among the parts of `self` (KeY's
    /// `variablesSubsume`), or the same if `exactly` (`variablesEqual`).
    pub fn subsumes_product(&self, a: &Monomial, b: &Monomial, exactly: bool) -> bool {
        let n = a.parts.len() + b.parts.len();
        let product: Vec<TermIdx> = a.parts.iter().chain(&b.parts).copied().collect();
        (if exactly {
            self.parts.len() == n
        } else {
            self.parts.len() >= n
        }) && Self::difference(&product, &self.parts).is_empty()
    }

    /// The least common reducible of `self` and `by`, divided by `by`
    /// ([`EvalOp::DivideLcrMonomials`]; KeY's `by.divideLCR(self)`); `None` if a coefficient is 0.
    pub fn divide_lcr(&self, by: &Monomial) -> Option<Monomial> {
        if self.coeff.is_zero() || by.coeff.is_zero() {
            return None;
        }
        let gcd = num_integer::Integer::gcd(&self.coeff, &by.coeff);
        Some(Monomial {
            parts: Self::difference(&self.parts, &by.parts),
            coeff: &self.coeff / gcd,
        })
    }
}

impl Numerals {
    fn digit(&self, d: OpDeclId) -> Option<u32> {
        self.digits.iter().position(|&x| x == d).map(|i| i as u32)
    }
}

impl TermPool {
    /// The value of the digits `t`: `_1(_2(end))` is 21 (the outermost digit is the last one),
    /// and `neg(...)` (only around all digits, possibly repeated) negates. `None` if `t` is not
    /// built this way, or the signature has no [`Numerals`].
    pub fn digits_value(&self, mut t: TermIdx) -> Option<BigInt> {
        let n = *self.signature().numerals()?;
        let mut negative = false;
        while self[self.op_of(t)].decl() == n.neg {
            negative = !negative;
            t = *self.subs_of(t).first()?;
        }
        // the digits from the last to the first
        let mut digits = Vec::new();
        loop {
            let decl = self[self.op_of(t)].decl();
            if decl == n.end {
                break;
            }
            digits.push(n.digit(decl)?);
            t = *self.subs_of(t).first()?;
        }
        let mut v = BigInt::zero();
        for d in digits.into_iter().rev() {
            v = v * 10u32 + d;
        }
        Some(if negative { -v } else { v })
    }

    /// The value of the number literal `t` (`lit(digits)`), if it is one.
    pub fn literal_value(&self, t: TermIdx) -> Option<BigInt> {
        let n = self.signature().numerals()?;
        if self[self.op_of(t)].decl() != n.lit {
            return None;
        }
        self.digits_value(*self.subs_of(t).first()?)
    }

    /// The digits of `v` (with `neg` around them if it is negative).
    pub fn mk_digits(&mut self, v: &BigInt) -> Result<TermIdx, LogicError> {
        let n = *self.signature().numerals().ok_or(LogicError::NoNumerals)?;
        let end = self.mk_op(n.end, &[], &[])?;
        let mut t = self.mk(end, &[])?;
        // the first digit innermost
        for c in v.magnitude().to_str_radix(10).bytes() {
            let d = self.mk_op(n.digits[(c - b'0') as usize], &[], &[])?;
            t = self.mk(d, &[t])?;
        }
        if v.is_negative() {
            let neg = self.mk_op(n.neg, &[], &[])?;
            t = self.mk(neg, &[t])?;
        }
        Ok(t)
    }

    /// The number literal `lit(digits)` of `v`.
    pub fn mk_literal(&mut self, v: &BigInt) -> Result<TermIdx, LogicError> {
        let n = *self.signature().numerals().ok_or(LogicError::NoNumerals)?;
        let digits = self.mk_digits(v)?;
        let lit = self.mk_op(n.lit, &[], &[])?;
        self.mk(lit, &[digits])
    }

    /// The truth constant `true` or `false`.
    pub fn mk_truth(&mut self, b: bool) -> Result<TermIdx, LogicError> {
        let [t, f] = self
            .signature()
            .numerals()
            .and_then(|n| n.truth)
            .ok_or(LogicError::NoNumerals)?;
        let op = self.mk_op(if b { t } else { f }, &[], &[])?;
        self.mk(op, &[])
    }

    /// The term of a [`Value`].
    pub fn mk_value(&mut self, v: &Value) -> Result<TermIdx, LogicError> {
        match v {
            Value::Int(i) => self.mk_literal(i),
            Value::Bool(b) => self.mk_truth(*b),
        }
    }

    /// `t` as a monomial: its factors (below `mul`) that are literals multiply the coefficient,
    /// the others are its parts. `None` if the signature has no multiplication.
    pub fn monomial(&self, t: TermIdx) -> Option<Monomial> {
        let mul = self.signature().numerals()?.mul?;
        let mut m = Monomial {
            parts: Vec::new(),
            coeff: BigInt::from(1),
        };
        let mut todo = vec![t];
        // in order, as KeY's `Analyser`; KeY prepends the parts, so they are reversed at the end
        while let Some(t) = todo.pop() {
            if self[self.op_of(t)].decl() == mul {
                let [a, b] = self.subs_of(t) else {
                    return None;
                };
                todo.push(*b);
                todo.push(*a);
            } else if let Some(c) = self.literal_value(t) {
                m.coeff *= c;
            } else {
                m.parts.push(t);
            }
        }
        m.parts.reverse();
        Some(m)
    }

    /// The term of a monomial, as KeY's `JMonomial.toTerm`: the parts multiplied from the left,
    /// times the coefficient unless it is 1 (the coefficient alone without parts).
    pub fn mk_monomial(&mut self, m: &Monomial) -> Result<TermIdx, LogicError> {
        let mul = self
            .signature()
            .numerals()
            .and_then(|n| n.mul)
            .ok_or(LogicError::NoNumerals)?;
        let mul = self.mk_op(mul, &[], &[])?;
        let c = self.mk_literal(&m.coeff)?;
        let Some((first, rest)) = m.parts.split_first() else {
            return Ok(c);
        };
        let mut t = *first;
        for p in rest {
            t = self.mk(mul, &[t, *p])?;
        }
        if m.coeff != BigInt::from(1) {
            t = self.mk(mul, &[t, c])?;
        }
        Ok(t)
    }

    /// The monomial operator `e` on `a` and `b`, if it is defined there.
    pub fn eval_monomial(&self, e: EvalOp, a: TermIdx, b: TermIdx) -> Option<Monomial> {
        let (a, b) = (self.monomial(a)?, self.monomial(b)?);
        match e {
            EvalOp::DivideMonomials => Some(a.reduce(&b)),
            EvalOp::DivideLcrMonomials => a.divide_lcr(&b),
            _ => None,
        }
    }

    /// The value `t` stands for as an argument of an evaluated operator: a literal's number.
    pub fn eval_value(&self, t: TermIdx) -> Option<Value> {
        self.literal_value(t).map(Value::Int)
    }

    /// What `t` evaluates to if its operator is evaluated ([`OpKind::Eval`]) and its arguments
    /// are literals it is defined for.
    pub fn eval_value_of(&self, t: TermIdx) -> Option<Value> {
        let OpKind::Eval(e) = self.signature().op_decl(self[self.op_of(t)].decl()).kind else {
            return None;
        };
        let [a, b] = self.subs_of(t) else {
            return None;
        };
        e.apply(&self.literal_value(*a)?, &self.literal_value(*b)?)
    }

    /// Evaluates `t` if its operator is evaluated ([`OpKind::Eval`]): `add(lit(1), lit(2))` is
    /// `lit(3)`, `lt(lit(1), lit(2))` is `true`. Rule templates call this for every node they
    /// build. A term that cannot be evaluated (an argument is not a literal, a division by zero,
    /// ...) is returned as it is.
    pub fn eval_op(&mut self, t: TermIdx) -> Result<TermIdx, LogicError> {
        if let OpKind::Eval(e) = self.signature().op_decl(self[self.op_of(t)].decl()).kind
            && e.is_monomial()
        {
            let [a, b] = self.subs_of(t) else {
                return Ok(t);
            };
            return match self.eval_monomial(e, *a, *b) {
                Some(m) => self.mk_monomial(&m),
                None => Ok(t),
            };
        }
        match self.eval_value_of(t) {
            Some(v) => self.mk_value(&v),
            None => Ok(t),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn i(x: i64) -> BigInt {
        BigInt::from(x)
    }

    #[test]
    fn division_rounds_to_a_non_negative_remainder() {
        for (a, b, q) in [
            (7, 2, 3),
            (-7, 2, -4),
            (7, -2, -3),
            (-7, -2, 4),
            (6, 3, 2),
            (-6, 3, -2),
            (0, 5, 0),
        ] {
            let got = div_euclid(&i(a), &i(b)).unwrap();
            assert_eq!(got, i(q), "{a} / {b}");
            let r = i(a) - &got * i(b);
            assert!(!r.is_negative() && r < i(b).abs(), "{a} / {b}");
        }
        assert_eq!(div_euclid(&i(1), &i(0)), None);
    }

    #[test]
    fn powers() {
        assert_eq!(pow(&i(2), &i(10)), Some(i(1024)));
        assert_eq!(pow(&i(-3), &i(3)), Some(i(-27)));
        assert_eq!(pow(&i(5), &i(0)), Some(i(1)));
        assert_eq!(pow(&i(0), &i(0)), Some(i(1)));
        assert_eq!(pow(&i(-1), &BigInt::from(u128::MAX)), Some(i(-1)));
        assert_eq!(pow(&i(2), &i(-1)), None);
        assert_eq!(pow(&i(2), &i(MAX_POW_BITS as i64 + 1)), None);
        let big = pow(&i(10), &i(40)).unwrap();
        assert!(big > BigInt::from(i128::MAX));
    }
}
