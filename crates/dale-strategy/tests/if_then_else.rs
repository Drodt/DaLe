//! The rules of `std::IfThenElse` that compare a conditional term with one of its branches.

mod common;

use common::*;
use dale_strategy::*;

fn proves(seq: &str) -> bool {
    let mut th = prop_problem_with(
        "\\use std::Int::*; \\predicates { p; } \\functions { a -> int; b -> int; }",
        &format!(
            "\\use std::FOL::*; \\use std::Eq::*; \\use std::Int::*; \\use std::IfThenElse::*; {seq}"
        ),
    );
    let s = th.problem.clone().unwrap();
    let costs = CompiledCosts::new(&th);
    let cfg = Config {
        max_steps: 500,
        stop_on_failure: true,
        ..Config::default()
    };
    prove_theory(&mut th, &costs, s, &cfg).closed
}

#[test]
fn comparison_with_a_branch() {
    // (if p then a else b) = a, and = b
    assert!(proves("p ==> eq(ifThenElse(p, a, b), a)"));
    assert!(proves("==> p, eq(ifThenElse(p, a, b), b)"));
    assert!(proves("eq(ifThenElse(p, a, b), a) ==> p, eq(b, a)"));
    assert!(proves("eq(ifThenElse(p, a, b), b), p ==> eq(a, b)"));
    // the other way around they do not hold (`ifthenelse_concrete4` once lacked a negation)
    assert!(!proves("==> p, eq(ifThenElse(p, a, b), a)"));
    assert!(!proves("p ==> eq(ifThenElse(p, a, b), b)"));
    assert!(!proves(
        "p ==> eq(ifThenElse(p, Z(_1(num)), Z(_0(num))), Z(_0(num)))"
    ));
}
