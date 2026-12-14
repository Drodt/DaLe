//! The substitution operator (`\subst`): rule templates evaluate it, patterns and problems keep
//! it literal.

use std::ops::ControlFlow;

use dale_logic::*;
use dale_theory::Theory;

const K: &str = r#"
\theory K {
  \sorts { \top Any; \formula Formula; \meta NUMBER; int; }
  \operators { \rigid all<S>{S: 0}(Formula) -> Formula; }
  \functions {
    \rigid \boundVar var<S>(NUMBER) -> S;
    \rigid \subst subst<S, T>{S: 1}(S, T) -> T;
    \rigid zero -> int;
  }
  \predicates { le(int, int); }
  \rules {
    allRight {
      \sortVar S;
      \schemaVar b: Formula;
      \skolemVar sk: S;
      \find(==> all<S>(b))
      \replacewith(==> subst(sk, b))
    }
    apply_subst {
      \sortVar S;
      \sortVar T;
      \schemaVar t: S;
      \schemaVar b: T;
      \find(subst<S, T>(t, b))
      \replacewith(subst<S, T>(t, b))
    }
    ground {
      \find(le(zero, zero) ==>)
      \replacewith(subst<int, Formula>(zero, le(zero, zero)) ==>)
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

fn show(th: &Theory, t: TermIdx) -> String {
    th.pool.show_term(th.names(), t).to_string()
}

/// Applies the sequent-find rule `name` at its first match; the new sequent.
fn apply_seq_rule(th: &mut Theory, name: &str) -> String {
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
fn templates_evaluate_substitutions() {
    let mut th = theory("==> all<int>(le(var(0), zero))");
    assert_eq!(apply_seq_rule(&mut th, "allRight"), " ==> le(sk_4_0, zero)");
    // under a further binder: the variable of the removed quantifier is index 1 there, and the
    // inner one stays (and is renumbered nowhere: it is bound inside)
    let mut th = theory("==> all<int>(all<int>(le(var(1), var(0))))");
    assert_eq!(
        apply_seq_rule(&mut th, "allRight"),
        " ==> all<int>(le(sk_4_0, var<int>[0]))"
    );
    // a ground substitution in a template is evaluated when the rule is loaded
    let mut th = theory("le(zero, zero) ==>");
    assert_eq!(apply_seq_rule(&mut th, "ground"), "le(zero, zero) ==> ");
}

#[test]
fn problems_keep_substitutions_for_apply_subst() {
    let mut th = theory("==> subst<int, Formula>(zero, le(var(0), zero))");
    let seq = th.problem.clone().unwrap();
    let f = seq.succedent().as_slice()[0];
    assert_eq!(
        show(&th, f),
        "subst<int, Formula>(zero, le(var<int>[0], zero))"
    );
    let r = th.rule_named("apply_subst").unwrap();
    let rule = &th.rules[r as usize];
    let mut b = Bindings::new(rule);
    let mut hit = None;
    let _ = match_term(&th.pool, rule, &seq, f, &mut b, &mut |m| {
        hit = Some(m.clone());
        ControlFlow::Break(())
    });
    let m = hit.expect("apply_subst matches the literal substitution");
    // the replacement is evaluated, so it is not the found term: strategies must not take it
    // for a rewrite to itself
    let Replace::Term(tmpl) = rule.goals()[0].replace else {
        panic!()
    };
    assert!(!instance_is(&th.pool, rule, &m, tmpl, f));
    let pos = PosInOccurrence::top_level(Side::Succedent, 0);
    let a = apply_rule(
        &mut th.pool,
        rule,
        r,
        &seq,
        Some(&pos),
        &m,
        SortCheck::Enforce,
    )
    .unwrap();
    let new = a.branches[0].sequent.succedent().as_slice()[0];
    assert_eq!(show(&th, new), "le(zero, zero)");
}

#[test]
fn the_subst_operator_has_a_fixed_shape() {
    let bad = |decl: &str| {
        let text = format!(
            r"\theory B {{ \sorts {{ \top Any; \formula Formula; int; }} \functions {{ {decl} }} }}"
        );
        Theory::load_text("B.dale", text).unwrap_err().to_string()
    };
    // wrong binding, wrong result, not generic
    let e = bad(r"\rigid \subst subst<S, T>{S: 0}(S, T) -> T;");
    assert!(e.contains("BadSubst"), "{e}");
    let e = bad(r"\rigid \subst subst<S, T>{S: 1}(S, T) -> S;");
    assert!(e.contains("BadSubst"), "{e}");
    let e = bad(r"\rigid \subst subst(int, int) -> int;");
    assert!(e.contains("BadSubst"), "{e}");
    let e = bad(r"\rigid \boundVar \subst subst<S, T>{S: 1}(S, T) -> T;");
    assert!(
        e.contains("one of \\boundVar, \\subst, \\swapBound and \\eval"),
        "{e}"
    );
}
