//! Number literals and the `\eval` operators of `Int` (KeY's `#add`, `#less`, ...).

use std::ops::ControlFlow;

use dale_logic::*;
use dale_theory::Theory;

fn int_problem(seq: &str) -> (Theory, Sequent) {
    let text = format!(
        "\\theory D {{ \\use std::Prop::*; \\use std::Eq::*; \\use std::Int::*; \\functions {{ x -> int; y -> int; z -> int; }} }}\n\
         \\problem {{ \\use std::Prop::*; \\use std::Eq::*; \\use std::Int::*; \\use D::*;\n  {seq}\n}}\n"
    );
    let th = Theory::load_text("Lit.dale", text).unwrap_or_else(|e| panic!("{e}"));
    let s = th.problem.clone().expect("a problem");
    (th, s)
}

/// The literal of `n` in problem syntax: `Z(_2(_1(num)))` is 12.
fn lit(n: &BigInt) -> String {
    let mut t = "num".to_owned();
    for c in n.magnitude().to_str_radix(10).chars() {
        t = format!("_{c}({t})");
    }
    if *n < BigInt::ZERO {
        t = format!("negLit({t})");
    }
    format!("Z({t})")
}

fn big(s: &str) -> BigInt {
    s.parse().unwrap()
}

#[test]
fn literals_of_any_size_are_read_and_built() {
    let (mut th, _) = int_problem("==> true");
    for s in [
        "0",
        "7",
        "-1",
        "170141183460469231731687303715884105727", // i128::MAX
        "-170141183460469231731687303715884105729", // i128::MIN - 1
        "123456789012345678901234567890123456789012345678901234567890",
    ] {
        let v = big(s);
        let t = th.pool.mk_literal(&v).unwrap();
        assert_eq!(th.pool.literal_value(t), Some(v.clone()), "{s}");
        assert_eq!(th.pool.show_term(th.names(), t).to_string(), lit(&v));
    }
}

#[test]
fn literal_rules_evaluate() {
    let huge = big("99999999999999999999999999999999999999999"); // > i128::MAX
    let one = BigInt::from(1);
    let cases: Vec<(&str, String, Option<String>)> = vec![
        (
            "add_literals",
            format!("eq(add({}, {}), x)", lit(&huge), lit(&one)),
            Some(format!("eq({}, x)", lit(&(&huge + &one)))),
        ),
        (
            "sub_literals",
            format!("eq(sub({}, {}), x)", lit(&-&huge), lit(&huge)),
            Some(format!("eq({}, x)", lit(&(-&huge - &huge)))),
        ),
        (
            "mul_literals",
            format!("eq(mul({}, {}), x)", lit(&huge), lit(&huge)),
            Some(format!("eq({}, x)", lit(&(&huge * &huge)))),
        ),
        // rounded to a non-negative remainder, as `div`
        (
            "div_literals",
            format!("eq(div({}, {}), x)", lit(&big("-7")), lit(&big("2"))),
            Some(format!("eq({}, x)", lit(&big("-4")))),
        ),
        (
            "div_literals",
            format!("eq(div({}, {}), x)", lit(&big("1")), lit(&big("0"))),
            None,
        ),
        (
            "pow_literals",
            format!("eq(pow({}, {}), x)", lit(&big("2")), lit(&big("130"))),
            Some(format!("eq({}, x)", lit(&(BigInt::from(1) << 130)))),
        ),
        (
            "pow_literals",
            format!("eq(pow({}, {}), x)", lit(&big("2")), lit(&big("-1"))),
            None,
        ),
        (
            "less_literals",
            format!("lt({}, {})", lit(&huge), lit(&(&huge + &one))),
            Some("true".into()),
        ),
        (
            "greater_literals",
            format!("gt({}, {})", lit(&huge), lit(&(&huge + &one))),
            Some("false".into()),
        ),
        (
            "leq_literals",
            format!("leq({}, {})", lit(&big("-3")), lit(&big("-3"))),
            Some("true".into()),
        ),
        (
            "qeq_literals",
            format!("geq({}, {})", lit(&big("-4")), lit(&big("-3"))),
            Some("false".into()),
        ),
        (
            "equal_literals",
            format!("eq({}, {})", lit(&huge), lit(&huge)),
            Some("true".into()),
        ),
        (
            "polySimp_addLiterals",
            format!(
                "eq(add(add(x, {}), {}), x)",
                lit(&big("2")),
                lit(&big("-5"))
            ),
            Some(format!("eq(add(x, {}), x)", lit(&big("-3")))),
        ),
        (
            "polySimp_mulLiterals",
            format!("eq(mul(mul(x, {}), {}), x)", lit(&huge), lit(&big("10"))),
            Some(format!("eq(mul(x, {}), x)", lit(&(&huge * 10)))),
        ),
        // the arguments must be literals
        (
            "add_literals",
            format!("eq(add(x, {}), x)", lit(&one)),
            None,
        ),
    ];
    for (rule, f, want) in cases {
        let (mut th, seq) = int_problem(&format!("==> {f}"));
        let got = rewrite_anywhere(&mut th, rule, &seq);
        assert_eq!(got, want, "{rule} on {f}");
    }
}

/// Applies `rule` at the first subterm (pre-order) of the succedent formula where it matches;
/// the new succedent formula, or `None` if it matches nowhere.
fn rewrite_anywhere(th: &mut Theory, rule: &str, seq: &Sequent) -> Option<String> {
    let f = seq.semisequent(Side::Succedent)[0];
    let r = th.rule_named(rule).unwrap();
    let mut todo = vec![(f, PosInTerm::top())];
    while let Some((t, pit)) = todo.pop() {
        let rule_ref = &th.rules[r as usize];
        let mut b = Bindings::new(rule_ref);
        let mut hit = None;
        let _ = match_term(&th.pool, rule_ref, seq, t, &mut b, &mut |m| {
            hit = Some(m.clone());
            ControlFlow::Break(())
        });
        if let Some(m) = hit {
            let pos = PosInOccurrence::new(Side::Succedent, 0, pit);
            let a = apply_rule(
                &mut th.pool,
                rule_ref,
                r,
                seq,
                Some(&pos),
                &m,
                SortCheck::Enforce,
            )
            .unwrap();
            let s = &a.branches[0].sequent;
            let t = s.semisequent(Side::Succedent)[0];
            return Some(th.pool.show_term(th.names(), t).to_string());
        }
        let subs = th.pool.subs_of(t).to_vec();
        for (i, s) in subs.into_iter().enumerate().rev() {
            todo.push((s, pit.down(i as u16)));
        }
    }
    None
}

#[test]
fn eval_operators_are_checked() {
    let bad = |decls: &str| {
        let text = format!(
            "\\theory B {{ \\use std::Prop::*; \\use std::Int::*; \\functions {{ {decls} }} }}"
        );
        Theory::load_text("B.dale", text).unwrap_err().to_string()
    };
    let e = bad(r"\rigid \eval(plus) f(int, int) -> int;");
    assert!(e.contains("unknown \\eval operation `plus`"), "{e}");
    let e = bad(r"\rigid \eval(add) f(int) -> int;");
    assert!(e.contains("BadEval"), "{e}");
    let e = bad(r"\rigid \subst \eval(add) f(int, int) -> int;");
    assert!(
        e.contains("one of \\boundVar, \\subst, \\swapBound and \\eval"),
        "{e}"
    );
    // without the literals of `Int`
    let e = Theory::load_text(
        "C.dale",
        "\\theory C { \\sorts { \\top Any; \\formula Formula; int; } \\functions { \\eval(add) f(int, int) -> int; } }",
    )
    .unwrap_err()
    .to_string();
    assert!(e.contains("need the number literals"), "{e}");
}

#[test]
fn rounding_to_the_smallest_remainder() {
    use dale_logic::numeral::divide_min_rem;
    // KeY's `Monomial.divide`: the remainder smallest by absolute value, positive before negative
    for (a, c, q) in [
        (7, 2, 3),
        (-7, 2, -4),
        (5, 3, 2),
        (4, 3, 1),
        (-5, 3, -2),
        (7, -2, -3),
        (6, 3, 2),
    ] {
        assert_eq!(
            divide_min_rem(&BigInt::from(a), &BigInt::from(c)),
            BigInt::from(q),
            "{a} / {c}"
        );
    }
}

fn show_all(th: &Theory, s: &Sequent, side: Side) -> Vec<String> {
    s.semisequent(side)
        .iter()
        .map(|&f| th.pool.show_term(th.names(), f).to_string())
        .collect()
}

#[test]
fn apply_eq_monomials_divides_by_the_equation() {
    let (mut th, seq) = int_problem(&format!(
        "eq(mul(x, {}), y) ==> eq(mul(mul(x, x), {}), z)",
        lit(&BigInt::from(2)),
        lit(&BigInt::from(7))
    ));
    // the dividend over 2x is x * 3 (7 = 3 * 2 + 1: remainder 1 beats -1)
    let got = rewrite_anywhere(&mut th, "apply_eq_monomials", &seq);
    assert_eq!(
        got.as_deref(),
        Some(
            "eq(add(mul(mul(x, Z(_3(num))), add(y, mul(mul(x, Z(_2(num))), Z(negLit(_1(num)))))), \
             mul(mul(x, x), Z(_7(num)))), z)"
        )
    );
}

#[test]
fn critical_pairs_of_equations() {
    let (mut th, seq) = int_problem(&format!(
        "eq(mul(x, {}), y), eq(mul(x, {}), z), eq(mul(x, {}), y) ==>",
        lit(&BigInt::from(2)),
        lit(&BigInt::from(3)),
        lit(&BigInt::from(0))
    ));
    let r = th.rule_named("polySimp_critPair").unwrap();
    let rule = &th.rules[r as usize];
    let mut b = Bindings::new(rule);
    let mut ms = Vec::new();
    let _ = match_sequent(&th.pool, rule, &seq, &mut b, &mut |m| {
        ms.push(m.clone());
        ControlFlow::Continue(())
    });
    // not with the equation of coefficient 0, as assumption or find: pairs of the two others,
    // and each with itself
    assert_eq!(ms.len(), 4);
    let mut added = Vec::new();
    for m in &ms {
        let a = apply_rule(&mut th.pool, rule, r, &seq, None, m, SortCheck::Enforce).unwrap();
        let ante = show_all(&th, &a.branches[0].sequent, Side::Antecedent);
        added.push(ante.last().unwrap().clone());
    }
    // 3 * (2x - y) + 2 * (z - 3x) = 0
    let want = "eq(add(mul(Z(_3(num)), add(mul(Z(negLit(_1(num))), y), mul(x, Z(_2(num))))), \
                mul(Z(_2(num)), add(z, mul(Z(negLit(_1(num))), mul(x, Z(_3(num))))))), Z(_0(num)))";
    assert!(added.iter().any(|f| f == want), "{added:#?}");
}
