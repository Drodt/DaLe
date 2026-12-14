//! Bounded sort variables: `\sortVar H \extends G;` lets `H` stand for `G` or any subsort of it.

use std::ops::ControlFlow;

use dale_logic::*;
use dale_theory::Theory;

const P: &str = r#"
\theory P {
  \sorts { \top Any; \formula Formula; A; B \extends A; C; }
  \functions {
    \rigid a -> A;
    \rigid b -> B;
    \rigid c -> C;
  }
  \predicates { rel(Any, Any); pr(Any); q(Any); }
  \rules {
    // `t` is of the sort of `x` or of a subsort of it
    below {
      \sortVar G;
      \sortVar H \extends G;
      \schemaVar x: G;
      \schemaVar t: H;
      \find(rel(x, t) ==>)
      \closegoal
    }
    // the bound may come after the bounded variable, and may be a sort
    below_later {
      \sortVar H \extends G;
      \sortVar G;
      \schemaVar x: G;
      \schemaVar t: H;
      \find(rel(x, t) ==>)
      \closegoal
    }
    below_a {
      \sortVar H \extends A;
      \schemaVar t: H;
      \find(pr(t) ==>)
      \closegoal
    }
    // `t` is free: the bound is checked when it is supplied
    free {
      \sortVar G;
      \sortVar H \extends G;
      \schemaVar x: G;
      \schemaVar t: H;
      \find(q(x) ==>)
      \add(rel(x, t) ==>)
    }
  }
}
"#;

fn theory(seq: &str) -> Theory {
    let th = Theory::load_text("P.dale", format!("{P} \\problem {{ \\use P::*; {seq} }}"))
        .unwrap_or_else(|e| panic!("{e}"));
    assert!(
        th.skipped.is_empty(),
        "{:?}",
        th.skipped.iter().map(|d| th.render(d)).collect::<Vec<_>>()
    );
    th
}

/// The first match of the sequent-find rule `name` on the problem, if any.
fn first_match(th: &Theory, name: &str) -> Option<Bindings> {
    let rule = &th.rules[th.rule_named(name).unwrap() as usize];
    let seq = th.problem.clone().unwrap();
    let mut b = Bindings::new(rule);
    let mut hit = None;
    let _ = match_sequent(&th.pool, rule, &seq, &mut b, &mut |m| {
        hit = Some(m.clone());
        ControlFlow::Break(())
    });
    hit
}

fn matches(seq: &str, name: &str) -> bool {
    first_match(&theory(seq), name).is_some()
}

#[test]
fn a_bounded_sort_variable_takes_the_bound_and_its_subsorts() {
    for rule in ["below", "below_later"] {
        assert!(matches("rel(a, b) ==>", rule), "{rule}: B is below A");
        assert!(matches("rel(a, a) ==>", rule), "{rule}: A is below A");
        assert!(matches("rel(c, c) ==>", rule), "{rule}: C is below C");
        assert!(!matches("rel(b, a) ==>", rule), "{rule}: A is not below B");
        assert!(!matches("rel(a, c) ==>", rule), "{rule}: C is not below A");
    }
}

#[test]
fn the_bound_can_be_a_sort() {
    assert!(matches("pr(a) ==>", "below_a"));
    assert!(matches("pr(b) ==>", "below_a"));
    assert!(!matches("pr(c) ==>", "below_a"));
}

#[test]
fn a_free_schema_variable_is_checked_when_it_is_set() {
    let th = theory("q(a), pr(b), pr(c) ==>");
    let rule = &th.rules[th.rule_named("free").unwrap() as usize];
    let m = first_match(&th, "free").expect("q(x) matches");
    let t = rule.free_svs()[0];
    let ante = th.problem.as_ref().unwrap().antecedent();
    let arg = |i: usize| th.pool.subs_of(ante[i])[0];
    let (a, b, c) = (arg(0), arg(1), arg(2));
    assert!(m.clone().set(&th.pool, rule, t, a).is_ok(), "A is below A");
    assert!(m.clone().set(&th.pool, rule, t, b).is_ok(), "B is below A");
    assert_eq!(
        m.clone().set(&th.pool, rule, t, c),
        Err(SetError::Mismatch),
        "C is not below A"
    );
}
