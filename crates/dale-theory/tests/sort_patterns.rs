//! Schema variables whose sort has sort variables inside (`\schemaVar p: Pair<E1, E2>;`).

use std::ops::ControlFlow;

use dale_logic::*;
use dale_theory::{LoadError, Theory};

const P: &str = r#"
\theory P {
  \sorts { \top Any; \formula Formula; \meta NUMBER; int; bool; Pair<A, B>; }
  \operators { \rigid exists<S>{S: 0}(Formula) -> Formula; }
  \functions {
    \rigid \boundVar var<S>(NUMBER) -> S;
    \rigid zero -> int;
    \rigid tt -> bool;
    \rigid pair<A, B>(A, B) -> Pair<A, B>;
    \rigid c -> Pair<int, bool>;
    \rigid d -> Pair<int, int>;
  }
  \predicates { pr<S>(S); eq<S>(S, S); }
  \rules {
    axiom {
      \sortVar E1;
      \sortVar E2;
      \schemaVar p: Pair<E1, E2>;
      \find(pr(p) ==>)
      \add(exists<E1>(exists<E2>(eq(pair<E1, E2>(var(1), var(0)), p))) ==>)
    }
    same {
      \sortVar E;
      \schemaVar p: Pair<E, E>;
      \find(pr(p) ==>)
      \closegoal
    }
    fixed {
      \sortVar E;
      \schemaVar p: Pair<int, E>;
      \find(pr(p) ==>)
      \closegoal
    }
    skolem {
      \sortVar E1;
      \sortVar E2;
      \schemaVar p: Pair<E1, E2>;
      \skolemVar sk: Pair<E1, E2>;
      \find(pr(p) ==>)
      \add(eq(sk, p) ==>)
    }
  }
}
"#;

fn load(seq: &str) -> Result<Theory, LoadError> {
    Theory::load_text("P.dale", format!("{P} \\problem {{ \\use P::*; {seq} }}"))
}

fn theory(seq: &str) -> Theory {
    let th = load(seq).unwrap_or_else(|e| panic!("{e}"));
    assert!(
        th.skipped.is_empty(),
        "{:?}",
        th.skipped.iter().map(|d| th.render(d)).collect::<Vec<_>>()
    );
    th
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
    let a = apply_rule_at(&mut th.pool, rule, r, &seq, None, &m, 3, SortCheck::Enforce).unwrap();
    // a rule that closes the goal leaves no sequent
    Some(a.branches.first().map_or(String::new(), |b| {
        th.pool.show_sequent(th.names(), &b.sequent).to_string()
    }))
}

#[test]
fn the_sort_variables_are_bound_to_the_arguments() {
    let mut th = theory("pr<Pair<int, bool>>(c) ==>");
    assert_eq!(
        apply(&mut th, "axiom").unwrap(),
        "pr<Pair<int, bool>>(c), \
         exists<int>(exists<bool>(eq<Pair<int, bool>>(pair<int, bool>(var<int>[1], var<bool>[0]), c))) ==> "
    );
    // a Skolem constant of the instantiated sort
    let mut th = theory("pr<Pair<int, bool>>(c) ==>");
    assert_eq!(
        apply(&mut th, "skolem").unwrap(),
        "pr<Pair<int, bool>>(c), eq<Pair<int, bool>>(sk_3_0, c) ==> "
    );
    // not a pair
    let mut th = theory("pr<int>(zero) ==>");
    assert!(apply(&mut th, "axiom").is_none());
}

#[test]
fn repeated_and_fixed_arguments_must_agree() {
    let mut th = theory("pr<Pair<int, bool>>(c) ==>");
    assert!(apply(&mut th, "same").is_none());
    assert!(apply(&mut th, "fixed").is_some());
    let mut th = theory("pr<Pair<int, int>>(d) ==>");
    assert!(apply(&mut th, "same").is_some());
    assert!(apply(&mut th, "fixed").is_some());
    let mut th = theory("pr<Pair<bool, bool>>(pair<bool, bool>(tt, tt)) ==>");
    assert!(apply(&mut th, "same").is_some());
    assert!(apply(&mut th, "fixed").is_none());
}
