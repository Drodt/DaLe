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
    pub const ALL: [EvalOp; 10] = [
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

    /// The value for the arguments `a` and `b`, if the operator is defined there.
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
