//! Bound variables in rules: `var(n)` is the variable of the `n`-th binder outwards in the same
//! pattern or template.

use std::ops::ControlFlow;

use dale_logic::*;
use dale_theory::{LoadError, Theory};

const V: &str = r#"
\theory V {
  \sorts { \top Any; \formula Formula; \meta NUMBER; int; }
  \operators {
    \rigid all<S>{S: 0}(Formula) -> Formula;
    \rigid exists<S>{S: 0}(Formula) -> Formula;
  }
  \functions {
    \rigid \boundVar var<S>(NUMBER) -> S;
    \rigid zero -> int;
    \rigid plus(int, int) -> int;
  }
  \predicates { le(int, int); pr<S>(S); eq<S>(S, S); }
"#;

fn load(rules: &str, seq: &str) -> Result<Theory, LoadError> {
    Theory::load_text(
        "V.dale",
        format!("{V} \\rules {{ {rules} }} }} \\problem {{ \\use V::*; {seq} }}"),
    )
}

fn theory(rules: &str, seq: &str) -> Theory {
    let th = load(rules, seq).unwrap_or_else(|e| panic!("{e}"));
    assert!(
        th.skipped.is_empty(),
        "{:?}",
        th.skipped.iter().map(|d| th.render(d)).collect::<Vec<_>>()
    );
    th
}

/// The messages of the skipped rules.
fn skipped(rules: &str) -> Vec<String> {
    let th = load(rules, "==>").unwrap_or_else(|e| panic!("{e}"));
    th.skipped.iter().map(|d| th.render(d)).collect()
}

/// Applies the sequent-find rule `name` at its first match; the new sequent, if it matches.
fn apply(th: &mut Theory, name: &str) -> Option<String> {
    let r = th.rule_named(name).unwrap();
    let rule = &th.rules[r as usize];
    let seq = th.problem.clone().unwrap();
    let mut b = Bindings::new(rule);
    let mut hit = None;
    let _ = match_sequent(&th.pool, rule, &seq, &mut b, &mut |m| {
        hit = Some(m.clone());
        ControlFlow::Break(())
    });
    let m = hit?;
    let a = apply_rule(&mut th.pool, rule, r, &seq, None, &m, SortCheck::Enforce).unwrap();
    // a rule that closes the goal leaves no sequent
    Some(a.branches.first().map_or(String::new(), |b| {
        th.pool.show_sequent(th.names(), &b.sequent).to_string()
    }))
}

#[test]
fn templates_bind_variables() {
    let rules = r#"
      intro {
        \schemaVar x: int;
        \find(le(x, zero) ==>)
        \add(==> exists<int>(all<int>(le(plus(var(1), var(0)), x))))
      }
      ground {
        \find(le(zero, zero) ==>)
        \add(==> exists<int>(le(var(0), zero)))
      }
    "#;
    let mut th = theory(rules, "le(plus(zero, zero), zero) ==>");
    assert_eq!(
        apply(&mut th, "intro").unwrap(),
        "le(plus(zero, zero), zero) ==> \
         exists<int>(all<int>(le(plus(var<int>[1], var<int>[0]), plus(zero, zero))))"
    );
    let mut th = theory(rules, "le(zero, zero) ==>");
    assert_eq!(
        apply(&mut th, "ground").unwrap(),
        "le(zero, zero) ==> exists<int>(le(var<int>[0], zero))"
    );
}

#[test]
fn the_sort_of_a_variable_comes_from_its_binder() {
    // a `\sortVar` binder: `eq` is inferred from the variable and `y`
    let rules = r#"
      axiom {
        \sortVar S;
        \schemaVar y: S;
        \find(pr(y) ==>)
        \add(==> exists<S>(eq(var(0), y)))
      }
      stated {
        \sortVar S;
        \schemaVar y: S;
        \find(pr(y) ==>)
        \add(==> exists<S>(eq(var<S>(0), y)))
      }
    "#;
    for rule in ["axiom", "stated"] {
        let mut th = theory(rules, "pr<int>(zero) ==>");
        assert_eq!(
            apply(&mut th, rule).unwrap(),
            "pr<int>(zero) ==> exists<int>(eq<int>(var<int>[0], zero))",
            "{rule}"
        );
    }
}

#[test]
fn patterns_match_bound_variables() {
    let rules = r#"
      ground { \find(all<int>(le(var(0), zero)) ==>) \closegoal }
      sv {
        \schemaVar x: int;
        \find(all<int>(le(var(0), x)) ==>)
        \replacewith(le(x, x) ==>)
      }
      generic {
        \sortVar S;
        \schemaVar y: S;
        \find(all(eq(var(0), y)) ==>)
        \replacewith(pr(y) ==>)
      }
    "#;
    let mut th = theory(rules, "all<int>(le(var(0), zero)) ==>");
    assert!(apply(&mut th, "ground").is_some());
    assert_eq!(apply(&mut th, "sv").unwrap(), "le(zero, zero) ==> ");
    let mut th = theory(rules, "all<int>(le(zero, zero)) ==>");
    assert!(apply(&mut th, "ground").is_none());
    assert!(apply(&mut th, "sv").is_none());
    // the binder's sort is a slot of the pattern, which the variable shares
    let mut th = theory(rules, "all<int>(eq<int>(var(0), zero)) ==>");
    assert_eq!(apply(&mut th, "generic").unwrap(), "pr<int>(zero) ==> ");
    let mut th = theory(rules, "all<int>(eq<int>(zero, zero)) ==>");
    assert!(apply(&mut th, "generic").is_none());
}

#[test]
fn bad_bound_variables() {
    let msgs = skipped(
        r#"
        unbound { \find(le(zero, zero) ==>) \add(==> exists<int>(le(var(1), zero))) }
        outside { \find(le(var(0), zero) ==>) \closegoal }
        unknown {
          \schemaVar x: int;
          \find(le(x, zero) ==>)
          \add(==> exists(le(var(0), x)))
        }
        mismatch { \find(le(zero, zero) ==>) \add(==> exists<int>(pr(var<Formula>(0)))) }
        "#,
    );
    let expect = [
        ("`unbound`", "`var(1)` is not bound here"),
        ("`outside`", "`var(0)` is not bound here"),
        ("`unknown`", "the sort of `var(0)` is not known"),
        ("`mismatch`", "another sort than its binder binds"),
    ];
    assert_eq!(msgs.len(), expect.len(), "{msgs:?}");
    for (m, (rule, msg)) in msgs.iter().zip(expect) {
        assert!(m.contains(rule) && m.contains(msg), "{m}");
    }
}
