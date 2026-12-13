//! Multiplying inequations of `std::Int` (`multiply_2_inEq*`, KeY's `inEqSimp_nonLin_multiply`)
//! splitting equations to prove (`splitEquationSucc`), non-negative squares and case distinctions
//! (`add_non_neg_square`, `sign_case_distinction`, `cut`), with the option `mode`.

mod common;

use common::*;
use dale_logic::StepId;
use dale_strategy::*;

fn problem(mode: &str, seq: &str) -> dale_theory::Theory {
    prop_problem_with(
        "\\use std::Int::*;
         \\functions { a -> int; b -> int; c -> int; d -> int; e -> int; }",
        &format!(
            "\\use std::FOL::*; \\use std::Eq::*; \\use std::Int::*;
             \\settings {{ mode = {mode}; }} {seq}"
        ),
    )
}

/// Proves `seq` with `mode`: whether it closed, and the applied rules.
fn prove(mode: &str, max_steps: usize, seq: &str) -> (bool, Vec<String>) {
    let mut th = problem(mode, seq);
    let s = th.problem.clone().unwrap();
    let costs = CompiledCosts::new(&th);
    let cfg = Config {
        max_steps,
        stop_on_failure: true,
        ..Config::default()
    };
    let out = prove_theory(&mut th, &costs, s, &cfg);
    let rules = (0..out.tree.num_steps())
        .map(|i| out.tree.step(StepId::from_usize(i)).application().rule)
        .map(|r| th.name(th.info[r as usize].name).to_string())
        .collect();
    (out.closed, rules)
}

/// `\assumes` pairs with expensive costs: postponing them, or dropping those that are `top`
/// anyway, the proof is that of a search that computes every cost on every goal.
#[test]
fn postponed_costs() {
    for seq in [
        "geq(a, Z(_2(num))), geq(b, c), geq(mul(a, c), d) ==> geq(mul(a, b), d)",
        "==> and(geq(mul(a, a), a), equiv(eq(mul(a, a), Z(_1(num))),
             or(eq(a, Z(_1(num))), eq(a, Z(negLit(_1(num)))))))",
        "geq(mul(a, b), Z(_1(num))), geq(mul(c, d), Z(_1(num))), geq(mul(a, c), Z(_1(num)))
         ==> geq(mul(b, d), Z(_1(num)))",
        // equations: candidates of `apply_eq_monomials` whose cost is `top` whatever the guard
        // says are dropped when found
        "eq(mul(a, b), add(c, Z(_1(num)))), eq(mul(a, c), d)
         ==> eq(mul(mul(a, b), c), add(mul(c, c), c))",
    ] {
        let mut th = problem("modelSearch", seq);
        let s = th.problem.clone().unwrap();
        let costs = CompiledCosts::new(&th);
        let postponed = (0..th.rules.len() as u32)
            .filter(|&r| {
                th.name(th.info[r as usize].name)
                    .starts_with("multiply_2_inEq")
            })
            .map(|r| costs.least_cost(r))
            .collect::<Vec<_>>();
        // `NONLIN_MULTIPLY + 100`, and at most 2 less for literals
        assert_eq!(postponed, [Some(Cost(1098)); 4]);
        let mut runs = [(true, true), (false, false)].map(|(incremental, check_agendas)| {
            let cp = th.pool.checkpoint();
            let cfg = Config {
                max_steps: 400,
                incremental,
                check_agendas,
                ..Config::default()
            };
            let out = prove_theory(&mut th, &costs, s.clone(), &cfg);
            th.pool.rollback(cp).unwrap();
            let steps = (0..out.tree.num_steps())
                .map(|i| out.tree.step(StepId::from_usize(i)))
                .map(|s| (s.node(), s.application().rule))
                .collect::<Vec<_>>();
            (out.closed, steps)
        });
        assert!(runs[0].0, "{seq}");
        let [a, b] = &mut runs;
        assert_eq!(a, b, "{seq}");
    }
}

/// No cut on a formula with a product: the conjunction is split. Linear formulas are cut on.
#[test]
fn no_cuts_on_products() {
    let used = |rules: &[String], r: &str| rules.iter().any(|x| x == r);
    let (closed, rules) = prove(
        "modelSearch",
        500,
        "==> and(geq(mul(a, a), Z(_0(num))), geq(mul(b, b), Z(_0(num))))",
    );
    assert!(closed && used(&rules, "andRight"), "{rules:?}");
    assert!(!used(&rules, "cut_direct"), "{rules:?}");
    let (closed, rules) = prove(
        "modelSearch",
        500,
        "geq(a, Z(_2(num))), geq(b, Z(_2(num)))
         ==> and(geq(mul(a, Z(_2(num))), Z(_1(num))), geq(b, Z(_1(num))))",
    );
    assert!(closed, "{rules:?}");
    let (_, rules) = prove("modelSearch", 20, "==> and(geq(a, c), geq(b, c))");
    assert!(used(&rules, "cut_direct"), "{rules:?}");
}

/// `0 / 0` has no value: `div_zero` leaves it alone, instead of coming back to the same goal.
#[test]
fn zero_by_zero() {
    let zero = "Z(_0(num))";
    let (closed, rules) = prove(
        "defOps",
        200,
        &format!("==> eq(div({zero}, {zero}), {zero})"),
    );
    assert!(
        !closed && !rules.iter().any(|r| r == "div_zero"),
        "{rules:?}"
    );
    assert!(rules.len() < 200, "{rules:?}");
    let (closed, rules) = prove(
        "defOps",
        200,
        &format!("==> or(eq(a, {zero}), eq(div({zero}, a), {zero}))"),
    );
    assert!(closed, "{rules:?}");
}

fn multiplications(rules: &[String]) -> usize {
    rules
        .iter()
        .filter(|r| r.starts_with("multiply_2_inEq"))
        .count()
}

/// The product of the left sides is the left side of another inequation.
#[test]
fn exactly_bounded() {
    for seq in [
        // a * b >= a * c, as a >= 0 and b >= c
        "geq(a, Z(_2(num))), geq(b, c), geq(mul(a, c), d) ==> geq(mul(a, b), d)",
        // (a - b)(c - d) >= 0
        "geq(a, b), geq(c, d) ==>
         geq(add(mul(a, c), mul(b, d)), add(mul(a, d), mul(b, c)))",
        "leq(a, b), geq(c, d) ==>
         leq(add(mul(a, c), mul(b, d)), add(mul(a, d), mul(b, c)))",
        "leq(a, b), leq(c, d) ==>
         geq(add(mul(a, c), mul(b, d)), add(mul(a, d), mul(b, c)))",
    ] {
        for mode in ["defOps", "modelSearch"] {
            let (closed, rules) = prove(mode, 2000, seq);
            assert!(closed, "{mode}: {seq}: {rules:?}");
            assert!(multiplications(&rules) > 0, "{mode}: {seq}: {rules:?}");
        }
        let (closed, rules) = prove("basic", 2000, seq);
        assert!(!closed, "{seq}");
        assert_eq!(multiplications(&rules), 0, "{seq}: {rules:?}");
    }
}

/// `d * e` is only a part of `c * d * e`: `modelSearch` multiplies, `defOps` does not. Without a
/// bound, neither does.
#[test]
fn partly_bounded() {
    let seq = "geq(d, a), geq(e, b), geq(mul(mul(c, d), e), a) ==>";
    let (closed, rules) = prove("modelSearch", 300, seq);
    assert!(!closed);
    assert!(multiplications(&rules) > 0, "{rules:?}");
    for (mode, seq) in [
        ("defOps", seq),
        ("defOps", "geq(d, a), geq(e, b) ==>"),
        ("modelSearch", "geq(d, a), geq(e, b) ==>"),
    ] {
        let (closed, rules) = prove(mode, 300, seq);
        assert!(!closed);
        assert_eq!(multiplications(&rules), 0, "{mode}: {seq}: {rules:?}");
    }
}

/// `defOps` multiplies at most 9 times on a branch (KeY allows one more while there are at most
/// 8). All 10 products of two of the atoms, and more, are bounded.
#[test]
fn limit_on_a_branch() {
    let atoms = ["a", "b", "c", "d", "e"];
    let mut ante = Vec::new();
    for (i, x) in atoms.iter().enumerate() {
        ante.push(format!("geq({x}, Z(_2(num)))"));
        for y in &atoms[i..] {
            ante.push(format!("geq(mul({x}, {y}), Z(_1(num)))"));
        }
    }
    let seq = format!("{} ==>", ante.join(", "));
    let (closed, rules) = prove("defOps", 5000, &seq);
    assert!(!closed && rules.len() < 5000);
    assert_eq!(multiplications(&rules), 9, "{rules:?}");
}

/// An equation to prove is split into two inequations, only with `modelSearch`. (The problem
/// `arith/divisionAssoc` needs it.)
#[test]
fn split_equations() {
    let seq = "==> eq(mul(a, b), c)";
    for (mode, split) in [("basic", false), ("defOps", false), ("modelSearch", true)] {
        let (closed, rules) = prove(mode, 500, seq);
        assert!(!closed);
        let found = rules.iter().any(|r| r == "splitEquationSucc");
        assert_eq!(found, split, "{mode}: {rules:?}");
    }
}

/// Squares are not negative, in every mode.
#[test]
fn squares() {
    for mode in ["basic", "defOps", "modelSearch"] {
        for seq in [
            "==> geq(mul(a, a), Z(_0(num)))",
            "leq(mul(a, a), Z(negLit(_5(num)))) ==>",
        ] {
            let (closed, rules) = prove(mode, 500, seq);
            assert!(closed, "{mode}: {seq}: {rules:?}");
            let found = rules.iter().any(|r| r == "add_non_neg_square");
            assert!(found, "{mode}: {seq}: {rules:?}");
        }
    }
}

/// Case distinctions on signs and cuts, only with `modelSearch`.
#[test]
fn case_distinctions() {
    for (rule, seq) in [
        // the signs of a, b, c and d
        (
            "sign_case_distinction",
            "geq(mul(a, b), Z(_1(num))), geq(mul(c, d), Z(_1(num))), geq(mul(a, c), Z(_1(num)))
             ==> geq(mul(b, d), Z(_1(num)))",
        ),
        // a <= 1 and a >= 2
        (
            "cut",
            "geq(a, Z(_0(num))), leq(mul(mul(a, a), a), Z(_7(num)))
             ==> leq(mul(mul(mul(a, a), a), a), Z(_1(num)))",
        ),
    ] {
        let (closed, rules) = prove("modelSearch", 2000, seq);
        assert!(closed, "{seq}: {rules:?}");
        assert!(rules.iter().any(|r| r == rule), "{seq}: {rules:?}");
        for mode in ["basic", "defOps"] {
            let (_, rules) = prove(mode, 2000, seq);
            let cases = ["sign_case_distinction", "cut"];
            let found = rules.iter().any(|r| cases.contains(&r.as_str()));
            assert!(!found, "{mode}: {seq}: {rules:?}");
        }
    }
}

#[test]
fn not_provable() {
    for seq in [
        "leq(mul(a, a), Z(_9(num))) ==> leq(a, Z(_2(num)))",
        "==> not(eq(mul(a, a), Z(_9(num))))",
        "eq(mul(a, a), Z(_4(num))) ==> eq(a, Z(_2(num)))",
        "geq(a, b), geq(c, d) ==> geq(mul(a, c), mul(b, d))",
        "geq(a, b), leq(c, d) ==>
         geq(add(mul(a, c), mul(b, d)), add(mul(a, d), mul(b, c)))",
        "==> eq(mul(a, b), a)",
    ] {
        for mode in ["defOps", "modelSearch"] {
            let (closed, rules) = prove(mode, 200, seq);
            assert!(!closed, "{mode}: {seq}: {rules:?}");
        }
    }
}
