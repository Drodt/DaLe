//! Shared by the tests: loading the propositional part of `RustyDL.theokey` with a few atoms,
//! stand-in costs for its rulesets, and random propositional formulas with their truth tables.
#![allow(dead_code)]

use dale_strategy::Cost;

#[path = "../../../dale-theory/tests/common/mod.rs"]
mod theory;
pub use theory::*;

/// Stand-in ruleset costs: the values of `Cost::CLOSE`, `Cost::REWRITE` and `Cost::DECOMPOSE`
/// that `RustyDL.theokey` uses, and a finite cost for `beta` (the theory says `top`, so that
/// branching rules are interactive only; without them few tautologies close).
pub const TABLE: [(&str, Cost); 4] = [
    ("closure", Cost(-15000)),
    ("concrete", Cost(-11000)),
    ("alpha", Cost(-7000)),
    ("beta", Cost(0)),
];

// ---------------------------------------------------------------- random formulas

/// xorshift64*.
pub struct Rng(pub u64);

impl Rng {
    pub fn next(&mut self) -> u64 {
        let mut x = self.0;
        x ^= x >> 12;
        x ^= x << 25;
        x ^= x >> 27;
        self.0 = x;
        x.wrapping_mul(0x2545_F491_4F6C_DD1D)
    }
    pub fn below(&mut self, n: u64) -> u64 {
        (self.next() >> 32) % n
    }
}

#[derive(Clone, Debug)]
pub enum F {
    Atom(usize),
    True,
    False,
    Not(Box<F>),
    Bin(&'static str, Box<F>, Box<F>),
}

pub fn random_formula(r: &mut Rng, depth: u32) -> F {
    if depth == 0 {
        return match r.below(10) {
            0 => F::True,
            1 => F::False,
            _ => F::Atom(r.below(ATOMS as u64) as usize),
        };
    }
    match r.below(12) {
        0 => random_formula(r, 0),
        1 | 2 => F::Not(Box::new(random_formula(r, depth - 1))),
        k => {
            let op = ["and", "or", "imp", "equiv"][(k as usize - 3) % 4];
            F::Bin(
                op,
                Box::new(random_formula(r, depth - 1)),
                Box::new(random_formula(r, depth - 1)),
            )
        }
    }
}

impl F {
    /// In the syntax of problem terms.
    pub fn text(&self) -> String {
        match self {
            F::Atom(i) => format!("p{i}"),
            F::True => "true".into(),
            F::False => "false".into(),
            F::Not(a) => format!("not({})", a.text()),
            F::Bin(op, a, b) => format!("{op}({}, {})", a.text(), b.text()),
        }
    }

    pub fn eval(&self, v: u32) -> bool {
        match self {
            F::Atom(i) => v >> i & 1 == 1,
            F::True => true,
            F::False => false,
            F::Not(a) => !a.eval(v),
            F::Bin(op, a, b) => {
                let (a, b) = (a.eval(v), b.eval(v));
                match *op {
                    "and" => a && b,
                    "or" => a || b,
                    "imp" => !a || b,
                    _ => a == b,
                }
            }
        }
    }

    pub fn is_tautology(&self) -> bool {
        (0..1u32 << ATOMS).all(|v| self.eval(v))
    }
}
