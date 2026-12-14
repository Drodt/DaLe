//! The operator that exchanges bound variables (`\swapBound`): rule templates evaluate it.

use std::ops::ControlFlow;

use dale_logic::*;
use dale_theory::Theory;

const K: &str = r#"
\theory K {
  \sorts { \top Any; \formula Formula; \meta NUMBER; int; bool; }
  \operators { \rigid all<S>{S: 0}(Formula) -> Formula; }
  \functions {
    \rigid \boundVar var<S>(NUMBER) -> S;
    \rigid \swapBound swap<T>(NUMBER, NUMBER, T) -> T;
    \rigid zero -> int;
  }
  \predicates { p(int, bool, int); }
  \rules {
    swapAll {
      \sortVar S;
      \sortVar T;
      \schemaVar phi: Formula;
      \find(==> all<S>(all<T>(phi)))
      \replacewith(==> all<T>(all<S>(swap(0, 1, phi))))
    }
    swapInner {
      \sortVar S;
      \sortVar T;
      \sortVar U;
      \schemaVar phi: Formula;
      \find(==> all<S>(all<T>(all<U>(phi))))
      \replacewith(==> all<S>(all<U>(all<T>(swap(0, 1, phi)))))
    }
  }
}
"#;

fn theory(seq: &str) -> Theory {
    let th = Theory::load_text("K.dale", format!("{K}\\problem {{ \\use K::*; {seq} }}"))
        .unwrap_or_else(|e| panic!("{e}"));
    assert!(th.skipped.is_empty(), "{:?}", th.skipped);
    th
}

/// Applies the rule `name` at its first match in the sequent; the new sequent.
fn apply(th: &mut Theory, name: &str) -> String {
    let r = th.rule_named(name).unwrap();
    let rule = &th.rules[r as usize];
    let seq = th.problem.clone().unwrap();
    let mut b = Bindings::new(rule);
    let mut hit = None;
    let _ = match_sequent(&th.pool, rule, &seq, &mut b, &mut |m| {
        hit = Some(m.clone());
        ControlFlow::Break(())
    });
    let m = hit.expect("a match");
    let a = apply_rule_at(&mut th.pool, rule, r, &seq, None, &m, 4, SortCheck::Enforce).unwrap();
    th.pool
        .show_sequent(th.names(), &a.branches[0].sequent)
        .to_string()
}

#[test]
fn swaps_two_quantifiers() {
    let mut th = theory("==> all<int>(all<bool>(p(var(1), var(0), zero)))");
    assert_eq!(
        apply(&mut th, "swapAll"),
        " ==> all<bool>(all<int>(p(var<int>[0], var<bool>[1], zero)))"
    );
}

#[test]
fn swaps_below_binders_and_keeps_other_variables() {
    // inside a further binder in `phi` the indices are shifted; the outermost variable stays
    let mut th = theory("==> all<int>(all<bool>(all<int>(all<int>(p(var(3), var(2), var(1))))))");
    assert_eq!(
        apply(&mut th, "swapInner"),
        " ==> all<int>(all<int>(all<bool>(all<int>(p(var<int>[3], var<bool>[1], var<int>[2])))))"
    );
}

#[test]
fn a_bad_declaration_is_refused() {
    // the indices are missing
    let bad = r#"
\theory K {
  \sorts { \top Any; \formula Formula; \meta NUMBER; }
  \functions { \rigid \swapBound swap<T>(NUMBER, T) -> T; }
}
\problem { \use K::*; ==> }
"#;
    let e = Theory::load_text("K.dale", bad).unwrap_err().to_string();
    assert!(e.contains("BadSwapBound"), "{e}");
}
