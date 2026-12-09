//! Division and modulo of `std::Int`: their definitions (`div_axiom`, `mod_axiom`, with the option
//! `mode`), polynomial division (`polyDiv_pullOut`, `polyMod_pullOut`), and the orientation of
//! integer equations.

mod common;

use common::*;
use dale_logic::StepId;
use dale_strategy::*;

/// Proves `seq` with `mode`: whether it closed, and the applied rules.
fn prove(mode: &str, seq: &str) -> (bool, Vec<String>) {
    let mut th = prop_problem_with(
        "\\use std::Int::*; \\predicates { p(int); }
         \\functions { a -> int; b -> int; c -> int; k -> int; }",
        &format!(
            "\\use std::FOL::*; \\use std::Eq::*; \\use std::Int::*;
             \\settings {{ mode = {mode}; }} {seq}"
        ),
    );
    let s = th.problem.clone().unwrap();
    let costs = CompiledCosts::new(&th);
    let cfg = Config {
        max_steps: 2000,
        stop_on_failure: true,
        ..Config::default()
    };
    let out = prove_theory(&mut th, &costs, s, &cfg);
    assert!(out.tree.num_steps() < 2000, "out of steps: {seq}");
    let rules = (0..out.tree.num_steps())
        .map(|i| out.tree.step(StepId::from_usize(i)).application().rule)
        .map(|r| th.name(th.info[r as usize].name).to_string())
        .collect();
    (out.closed, rules)
}

#[test]
fn definitions() {
    for seq in [
        // a / 3 * 3 <= a, and the remainder is between 0 and 2, also for a negative divisor
        "==> leq(mul(div(a, Z(_3(num))), Z(_3(num))), a)",
        "==> geq(mod(a, Z(_3(num))), Z(_0(num)))",
        "==> leq(mod(a, Z(_3(num))), Z(_2(num)))",
        "==> geq(mod(a, Z(negLit(_3(num)))), Z(_0(num)))",
        "==> leq(mod(a, Z(negLit(_3(num)))), Z(_2(num)))",
        "geq(a, Z(_6(num))) ==> geq(div(a, Z(_3(num))), Z(_2(num)))",
    ] {
        let (closed, rules) = prove("defOps", seq);
        assert!(closed, "{seq}: {rules:?}");
        assert!(rules.iter().any(|r| r == "div_axiom"), "{seq}: {rules:?}");
        // `modelSearch` includes `defOps`; `basic` does not use the definitions
        assert!(prove("modelSearch", seq).0, "{seq}");
        let (closed, rules) = prove("basic", seq);
        assert!(!closed, "{seq}");
        assert!(
            !rules.iter().any(|r| r == "div_axiom" || r == "mod_axiom"),
            "{seq}: {rules:?}"
        );
    }
}

#[test]
fn polynomial_division() {
    for mode in ["basic", "defOps"] {
        for seq in [
            // (a * 3) / 2 = a + a / 2
            "==> eq(div(mul(a, Z(_3(num))), Z(_2(num))), add(a, div(a, Z(_2(num)))))",
            // (a * b + c) % b = c % b
            "==> eq(mod(add(mul(a, b), c), b), mod(c, b))",
            // modulo the equation a * k * 2 = b: b % a = 0
            "eq(mul(mul(a, k), Z(_2(num))), b) ==> eq(mod(b, a), Z(_0(num)))",
        ] {
            let (closed, rules) = prove(mode, seq);
            assert!(closed, "{mode}: {seq}: {rules:?}");
        }
    }
}

/// Nothing follows about a division by 0, nor too much about others.
#[test]
fn not_provable() {
    for seq in [
        "==> eq(div(a, Z(_0(num))), Z(_0(num)))",
        "==> eq(div(Z(_0(num)), Z(_0(num))), Z(_0(num)))",
        "==> eq(div(Z(_0(num)), a), Z(_0(num)))",
        "==> geq(mod(a, b), Z(_0(num)))",
        "==> eq(div(mul(a, b), b), a)",
        "==> leq(mod(a, Z(_3(num))), Z(_1(num)))",
        // the quotient of a bound variable is not the same for all its values
        "==> all<int>(eq(div(var(0), Z(_2(num))), div(a, Z(_2(num)))))",
        "all<int>(p(div(var(0), Z(_2(num))))) ==> false",
    ] {
        let (closed, rules) = prove("defOps", seq);
        assert!(!closed, "{seq}: {rules:?}");
    }
}

/// Integer equations are oriented by the order of monomials, as the normalisation does: with the
/// term order, `eq_symm` turned `a / (c * b) = (a / c) / b * 1` around forever.
#[test]
fn orienting_equations_terminates() {
    let seq = "==> eq(div(a, mul(b, c)), div(div(a, c), b))";
    assert!(!prove("basic", seq).0);
    // and rewriting uses equations with a product on the left
    let (closed, rules) = prove("basic", "eq(mul(a, a), b), eq(mul(a, a), c) ==> eq(b, c)");
    assert!(closed, "{rules:?}");
}
