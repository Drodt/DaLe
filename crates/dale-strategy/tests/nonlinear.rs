//! Non-linear integer arithmetic of `std::Int`: dividing an (in)equation on a product by a bound
//! of one of its factors (`divide_inEq*`, `divide_eq*`), as KeY's `inEqSimp_nonLin_divide`,
//! `_pos` and `_neg`.

mod common;

use common::*;
use dale_logic::StepId;
use dale_strategy::*;

/// Whether `x REL BOUND, x * y REL BOUND ==> y REL BOUND` (as `(op, literal)`) is proved, and the
/// division rules applied.
fn divide(x: (&str, i32), prod: (&str, i32), y: (&str, i32)) -> (bool, Vec<String>) {
    let lit = |n: i32| match n {
        0.. => format!("Z(_{n}(num))"),
        _ => format!("Z(negLit(_{}(num)))", -n),
    };
    let mut th = prop_problem_with(
        "\\use std::Int::*; \\functions { x -> int; y -> int; }",
        &format!(
            "\\use std::FOL::*; \\use std::Eq::*; \\use std::Int::*;
             {}(x, {}), {}(mul(x, y), {}) ==> {}(y, {})",
            x.0,
            lit(x.1),
            prod.0,
            lit(prod.1),
            y.0,
            lit(y.1)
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
    assert!(out.tree.num_steps() < 2000, "out of steps");
    let rules = (0..out.tree.num_steps())
        .map(|i| out.tree.step(StepId::from_usize(i)).application().rule)
        .map(|r| th.name(th.info[r as usize].name).to_string())
        .filter(|n| n.starts_with("divide_"))
        .collect();
    (out.closed, rules)
}

#[test]
fn bounds_of_a_factor() {
    for (rule, x, prod, y) in [
        ("divide_inEq0", ("geq", 2), ("leq", 7), ("leq", 3)),
        ("divide_inEq1", ("geq", 0), ("leq", -1), ("leq", -1)),
        ("divide_inEq2", ("geq", 2), ("geq", -7), ("geq", -3)),
        ("divide_inEq3", ("geq", 0), ("geq", 1), ("geq", 1)),
        ("divide_inEq4", ("leq", -2), ("geq", -7), ("leq", 3)),
        ("divide_inEq5", ("leq", 0), ("geq", 1), ("leq", -1)),
        ("divide_inEq6", ("leq", -2), ("leq", 7), ("geq", -3)),
        ("divide_inEq7", ("leq", 0), ("leq", -1), ("geq", 1)),
        ("divide_eq0", ("geq", 2), ("eq", 7), ("leq", 3)),
        ("divide_eq1", ("geq", 0), ("eq", -1), ("leq", -1)),
        ("divide_eq2", ("geq", 2), ("eq", -7), ("geq", -3)),
        ("divide_eq3", ("geq", 0), ("eq", 1), ("geq", 1)),
        ("divide_eq4", ("leq", -2), ("eq", -7), ("leq", 3)),
        ("divide_eq5", ("leq", 0), ("eq", 1), ("leq", -1)),
        ("divide_eq6", ("leq", -2), ("eq", 7), ("geq", -3)),
        ("divide_eq7", ("leq", 0), ("eq", -1), ("geq", 1)),
    ] {
        let (closed, rules) = divide(x, prod, y);
        assert!(closed, "{rule}: not proved, applied {rules:?}");
        assert!(rules.iter().any(|r| r == rule), "{rule}: {rules:?}");
    }
}

/// A bound that does not follow: the rules stop instead of dividing again and again.
#[test]
fn division_terminates() {
    let (closed, rules) = divide(("geq", 2), ("leq", 7), ("leq", 2));
    assert!(!closed);
    assert!(!rules.is_empty());
    let (closed, _) = divide(("geq", 0), ("leq", 7), ("leq", 7));
    assert!(!closed, "`x` may be 0");
}
