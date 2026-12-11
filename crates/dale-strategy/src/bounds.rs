//! The least value of a cost expression, for any candidate on any goal.
//!
//! An interval analysis of the compiled expression: builtins that read the candidate may return
//! anything, both branches of an `if` may be taken. That is enough for the costs it is made for,
//! which are a constant and small adjustments, or `top`.

use dale_syn::ir::BinOp;

use crate::cost::Cost;
use crate::eval::{B, CExpr, Val};

/// The values between `lo` and `hi`; `top` is infinite. A value that is not a number (an error in
/// the evaluation) makes the whole cost `top`, so it is in every range.
#[derive(Clone, Copy, Debug, PartialEq)]
struct Range {
    lo: f64,
    hi: f64,
}

/// Integers up to here are exact as `f64`, also after an addition.
const EXACT: f64 = (1u64 << 52) as f64;

impl Range {
    const ANY: Range = Range {
        lo: f64::NEG_INFINITY,
        hi: f64::INFINITY,
    };

    /// The range from `lo` to `hi`, rounded outwards to whole numbers (costs are truncated
    /// somewhere in between). Bounds that are undefined or not exact are dropped.
    fn new(lo: f64, hi: f64) -> Range {
        let exact = |x: f64| x.abs() <= EXACT;
        Range {
            lo: if exact(lo) || lo == f64::INFINITY {
                lo.floor()
            } else {
                f64::NEG_INFINITY
            },
            hi: if exact(hi) { hi.ceil() } else { f64::INFINITY },
        }
    }

    fn join(self, o: Range) -> Range {
        Range::new(self.lo.min(o.lo), self.hi.max(o.hi))
    }

    fn is_finite(self) -> bool {
        self.lo.is_finite() && self.hi.is_finite()
    }

    fn times(self, o: Range) -> Range {
        if !self.is_finite() || !o.is_finite() {
            return Range::ANY;
        }
        let ps = [
            self.lo * o.lo,
            self.lo * o.hi,
            self.hi * o.lo,
            self.hi * o.hi,
        ];
        Range::new(
            ps.into_iter().fold(f64::INFINITY, f64::min),
            ps.into_iter().fold(f64::NEG_INFINITY, f64::max),
        )
    }

    /// `scale(self, f)`.
    fn scaled(self, f: f64) -> Range {
        if f > 0.0 {
            Range::new(self.lo * f, self.hi * f)
        } else if f < 0.0 {
            Range::new(self.hi * f, self.lo * f)
        } else {
            Range::new(0.0, 0.0)
        }
    }
}

/// A cost that `e` is never below, if there is one.
pub(crate) fn least(e: &CExpr) -> Option<Cost> {
    let lo = range(e, &mut Vec::new()).lo;
    lo.is_finite().then_some(Cost(lo as i64))
}

/// The values of `e`. `locals`: the ranges of the `let`s around it, by slot, the innermost last.
fn range(e: &CExpr, locals: &mut Vec<(u32, Range)>) -> Range {
    match e {
        CExpr::Lit(v) => number(*v).map_or(Range::ANY, |x| Range::new(x, x)),
        CExpr::Local(s) => locals
            .iter()
            .rev()
            .find(|(t, _)| t == s)
            .map_or(Range::ANY, |&(_, r)| r),
        CExpr::Neg(x) => {
            let r = range(x, locals);
            Range::new(-r.hi, -r.lo)
        }
        CExpr::Bin(op, a, b) => {
            let (a, b) = (range(a, locals), range(b, locals));
            match op {
                BinOp::Add => Range::new(a.lo + b.lo, a.hi + b.hi),
                BinOp::Sub => Range::new(a.lo - b.hi, a.hi - b.lo),
                BinOp::Mul => a.times(b),
                _ => Range::ANY,
            }
        }
        CExpr::If(_, a, b) => range(a, locals).join(range(b, locals)),
        CExpr::Let(s, x, body) => {
            let r = range(x, locals);
            locals.push((*s, r));
            let out = range(body, locals);
            locals.pop();
            out
        }
        CExpr::Call(B::Scale, args) => match &**args {
            [x, f] => match f.as_lit().and_then(number) {
                Some(f) => range(x, locals).scaled(f),
                None => Range::ANY,
            },
            _ => Range::ANY,
        },
        CExpr::Call(b @ (B::Min | B::Max), args) => match &**args {
            [x, y] => {
                let (x, y) = (range(x, locals), range(y, locals));
                if *b == B::Min {
                    Range::new(x.lo.min(y.lo), x.hi.min(y.hi))
                } else {
                    Range::new(x.lo.max(y.lo), x.hi.max(y.hi))
                }
            }
            _ => Range::ANY,
        },
        CExpr::Call(..)
        | CExpr::Sv(_)
        | CExpr::Unsupported(_)
        | CExpr::Not(_)
        | CExpr::Fold { .. } => Range::ANY,
    }
}

fn number(v: Val) -> Option<f64> {
    match v {
        Val::Cost(c) if c.is_top() => Some(f64::INFINITY),
        Val::Cost(c) => Some(c.0 as f64),
        Val::Int(i) => Some(i as f64),
        Val::Float(f) => Some(f),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn cost(c: i64) -> CExpr {
        CExpr::Lit(Val::Cost(Cost(c)))
    }
    fn top() -> CExpr {
        CExpr::Lit(Val::Cost(Cost::TOP))
    }
    fn unknown() -> CExpr {
        CExpr::Call(B::FindDepth, Box::new([]))
    }
    fn either(a: CExpr, b: CExpr) -> CExpr {
        CExpr::If(Box::new(unknown()), Box::new(a), Box::new(b))
    }
    fn bin(op: BinOp, a: CExpr, b: CExpr) -> CExpr {
        CExpr::Bin(op, Box::new(a), Box::new(b))
    }
    fn scale(x: CExpr, f: f64) -> CExpr {
        CExpr::Call(B::Scale, Box::new([x, CExpr::Lit(Val::Float(f))]))
    }

    #[test]
    fn least_values() {
        use BinOp::*;
        let l = |e: CExpr| least(&e).map(|c| c.0);
        assert_eq!(l(either(cost(5), top())), Some(5));
        assert_eq!(l(either(cost(5), unknown())), None);
        assert_eq!(l(bin(Add, unknown(), cost(5))), None);
        let x = || either(cost(-200), cost(100));
        assert_eq!(l(bin(Add, cost(1000), scale(x(), 0.01))), Some(998));
        assert_eq!(l(bin(Add, cost(1000), scale(x(), -0.01))), Some(999));
        assert_eq!(l(scale(top(), 0.0)), Some(0));
        assert_eq!(l(bin(Sub, cost(0), x())), Some(-100));
        assert_eq!(l(bin(Sub, cost(0), top())), None);
        assert_eq!(l(bin(Mul, x(), x())), Some(-20000));
        assert_eq!(l(CExpr::Neg(Box::new(x()))), Some(-100));
        // rounded down: costs truncate fractions
        assert_eq!(l(scale(cost(-5), 0.5)), Some(-3));
        // a `let` hides an outer one of the same slot only in its body
        let inner = CExpr::Let(0, Box::new(cost(7)), Box::new(CExpr::Local(0)));
        let e = CExpr::Let(
            0,
            Box::new(cost(1)),
            Box::new(bin(Add, inner, CExpr::Local(0))),
        );
        assert_eq!(l(e), Some(8));
        assert_eq!(l(CExpr::Local(0)), None);
        // huge costs are not exact as `f64`
        assert_eq!(l(cost(i64::MAX - 1)), None);
    }
}
