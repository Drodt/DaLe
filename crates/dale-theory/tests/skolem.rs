//! Skolem schema variables (`\skolemVar`) and rule sort variables (`\sortVar`): lowering,
//! application with fresh constants, and their place in the term order.

use std::cmp::Ordering;
use std::ops::ControlFlow;

use dale_logic::*;
use dale_theory::{LoadError, Theory};

const K: &str = r#"
\theory K {
  \sorts { \top Any; \formula Formula; \meta NUMBER; int; }
  \operators { \rigid all<S>{S: 0}(Formula) -> Formula; }
  \functions {
    \rigid \boundVar var<S>(NUMBER) -> S;
    \rigid subst<S, T>{S: 1}(S, T) -> T;
    \rigid zero -> int;
    \rigid f(int) -> int;
  }
  \predicates { le(int, int); eq(int, int); }
  \rules {
    allRight {
      \sortVar S;
      \schemaVar b: Formula;
      \skolemVar sk: S;
      \find(==> all<S>(b))
      \replacewith(==> subst(sk, b))
    }
    name {
      \schemaVar t: int;
      \skolemVar[definitional] c: int;
      \find(f(t))
      \add(eq(f(t), c) ==>)
    }
    two {
      \skolemVar x: int;
      \skolemVar y: int;
      \find(le(zero, zero) ==>)
      \replacewith(le(x, y) ==>)
    }
  }
}
\problem {
  \use K::*;
  le(f(zero), zero), le(zero, zero) ==> all<int>(le(var(0), zero)), all<int>(le(f(var(0)), zero))
}
"#;

fn theory() -> Theory {
    let th = Theory::load_text("K.dale", K).unwrap_or_else(|e| panic!("{e}"));
    assert!(th.skipped.is_empty(), "{:?}", th.skipped);
    th
}

fn show(th: &Theory, t: TermIdx) -> String {
    th.pool.show_term(th.names(), t).to_string()
}

/// The first match of a sequent-find rule.
fn sequent_match(th: &Theory, rule: &Rule) -> Bindings {
    let seq = th.problem.clone().unwrap();
    let mut b = Bindings::new(rule);
    let mut hit = None;
    let _ = match_sequent(&th.pool, rule, &seq, &mut b, &mut |m| {
        hit = Some(m.clone());
        ControlFlow::Break(())
    });
    hit.expect("a match")
}

#[test]
fn skolem_and_sort_variables_are_lowered() {
    let th = theory();
    let all_right = &th.rules[th.rule_named("allRight").unwrap() as usize];
    let [sk] = all_right.skolem_svs() else {
        panic!()
    };
    assert_eq!(
        all_right.sv(*sk).kind,
        SvKind::Skolem {
            definitional: false
        }
    );
    // the sort variable is generic slot 0, bound by `all<S>`
    assert_eq!(all_right.sv(*sk).sort, SortReq::Slot(0));
    // nobody supplies a Skolem schema variable: the rule is automatic
    assert!(all_right.free_svs().is_empty());

    let name = &th.rules[th.rule_named("name").unwrap() as usize];
    let c = name.skolem_svs()[0];
    assert_eq!(name.sv(c).kind, SvKind::Skolem { definitional: true });
    assert!(matches!(name.sv(c).sort, SortReq::Sub(_)));
    assert_eq!(
        th.rules[th.rule_named("two").unwrap() as usize]
            .skolem_svs()
            .len(),
        2
    );
    // both Skolem operators are declared
    assert!(th.sig.skolem(false).is_some() && th.sig.skolem(true).is_some());
}

#[test]
fn applying_makes_a_fresh_constant_of_the_bound_sort() {
    let mut th = theory();
    let r = th.rule_named("allRight").unwrap();
    let rule = &th.rules[r as usize];
    let seq = th.problem.clone().unwrap();
    let m = sequent_match(&th, rule);
    // without a depth there is no fresh constant
    let e = apply_rule(&mut th.pool, rule, r, &seq, None, &m, SortCheck::Enforce).unwrap_err();
    assert_eq!(e, ApplyError::NoDepth);

    let a = apply_rule_at(&mut th.pool, rule, r, &seq, None, &m, 7, SortCheck::Enforce).unwrap();
    let new = a.branches[0].sequent.succedent().as_slice()[0];
    assert_eq!(
        show(&th, new),
        "subst<int, Formula>(sk_7_0, le(var<int>[0], zero))"
    );
    // the instantiation records the constant; its sort is the quantifier's
    let sk = rule.skolem_svs()[0];
    let c = a.app.inst.svs[sk.0 as usize].expect("recorded");
    let id = th.pool.skolem_id(th.pool.op_of(c)).unwrap();
    assert_eq!(
        id,
        SkolemId {
            definitional: false,
            depth: 7,
            index: 0
        }
    );
    assert_eq!(show(&th, c), "sk_7_0");
    assert_eq!(
        th.pool
            .show_sort(th.names(), th.pool.sort_of(c))
            .to_string(),
        "int"
    );

    // the same depth gives the same constant (a sibling branch, a replay, another worker)
    let b = apply_rule_at(&mut th.pool, rule, r, &seq, None, &m, 7, SortCheck::Enforce).unwrap();
    assert_eq!(b.app.inst, a.app.inst);
}

#[test]
fn several_skolem_variables_get_their_numbers() {
    let mut th = theory();
    let r = th.rule_named("two").unwrap();
    let rule = &th.rules[r as usize];
    let seq = th.problem.clone().unwrap();
    let m = sequent_match(&th, rule);
    let a = apply_rule_at(&mut th.pool, rule, r, &seq, None, &m, 2, SortCheck::Enforce).unwrap();
    let new = a.branches[0].sequent.antecedent().as_slice();
    assert!(
        new.iter().any(|&t| show(&th, t) == "le(sk_2_0, sk_2_1)"),
        "{:?}",
        new.iter().map(|&t| show(&th, t)).collect::<Vec<_>>()
    );
}

#[test]
fn definitional_constants_name_closed_terms_only() {
    let mut th = theory();
    let r = th.rule_named("name").unwrap();
    let rule = &th.rules[r as usize];
    let seq = th.problem.clone().unwrap();
    // every `f(..)` of the sequent, with its position
    let mut found = Vec::new();
    for (side, i, f) in [
        (Side::Antecedent, 0, seq.antecedent().as_slice()[0]),
        (Side::Succedent, 1, seq.succedent().as_slice()[1]),
    ] {
        SubtermWalk::default().walk(&th.pool, f, |t, pos| {
            let mut b = Bindings::new(rule);
            let _ = match_term(&th.pool, rule, &seq, t, &mut b, &mut |m| {
                found.push((PosInOccurrence::new(side, i, pos.clone()), m.clone()));
                ControlFlow::Break(())
            });
            true
        });
    }
    // `f(zero)` matches; `f(var(0))` under the quantifier does not (its constant would depend on
    // the bound variable)
    let [(pos, m)] = &found[..] else {
        panic!("{} matches", found.len())
    };
    assert_eq!(pos.side, Side::Antecedent);
    let a = apply_rule_at(
        &mut th.pool,
        rule,
        r,
        &seq,
        Some(pos),
        m,
        3,
        SortCheck::Enforce,
    )
    .unwrap();
    let ante = a.branches[0].sequent.antecedent().as_slice();
    assert!(
        ante.iter().any(|&t| show(&th, t) == "eq(f(zero), def_3_0)"),
        "{:?}",
        ante.iter().map(|&t| show(&th, t)).collect::<Vec<_>>()
    );

    // applied at the term under the quantifier anyway: refused
    let under = PosInOccurrence::new(Side::Succedent, 1, PosInTerm::from_path(&[0, 0]));
    let t = under.sub_term(&th.pool, &seq).unwrap();
    assert_eq!(show(&th, t), "f(var<int>[0])");
    let e = apply_rule_at(
        &mut th.pool,
        rule,
        r,
        &seq,
        Some(&under),
        m,
        3,
        SortCheck::Enforce,
    )
    .unwrap_err();
    assert_eq!(e, ApplyError::SkolemDependsOnBinder);
}

#[test]
fn definitional_constants_are_smallest_and_newest_first() {
    let mut th = theory();
    let zero = th.pool.subs_of(int_atom(&th))[1];
    let int = th.pool.sort_of(zero);
    let def = |th: &mut Theory, depth| {
        th.pool
            .mk_skolem(
                int,
                SkolemId {
                    definitional: true,
                    depth,
                    index: 0,
                },
            )
            .unwrap()
    };
    let sk = |th: &mut Theory, depth| {
        th.pool
            .mk_skolem(
                int,
                SkolemId {
                    definitional: false,
                    depth,
                    index: 0,
                },
            )
            .unwrap()
    };
    let (d3, d5, s3, s5) = (
        def(&mut th, 3),
        def(&mut th, 5),
        sk(&mut th, 3),
        sk(&mut th, 5),
    );
    let f = th.ops_named("f")[0];
    let f_zero = th.pool.mk_inferred(f, &[], &[zero]).unwrap();
    let cmp = |a, b| th.order.compare(&th.pool, a, b);
    // below every other symbol, also below delta Skolem constants and `zero`
    assert_eq!(cmp(d3, zero), Some(Ordering::Less));
    assert_eq!(cmp(d3, s3), Some(Ordering::Less));
    assert_eq!(cmp(d3, f_zero), Some(Ordering::Less));
    // the newest is smallest
    assert_eq!(cmp(d5, d3), Some(Ordering::Less));
    // delta constants keep the default position: compared like constants, the oldest smallest
    assert_eq!(cmp(s3, s5), Some(Ordering::Less));
    assert_eq!(cmp(s3, s3), Some(Ordering::Equal));
}

/// `le(zero, zero)` of the problem.
fn int_atom(th: &Theory) -> TermIdx {
    th.problem.clone().unwrap().antecedent().as_slice()[1]
}

fn load_rule(rule: &str) -> Result<Theory, LoadError> {
    let text = K.replacen("\\rules {", &format!("\\rules {{ {rule}"), 1);
    Theory::load_text("K.dale", text)
}

fn skipped(rule: &str) -> String {
    let th = load_rule(rule).unwrap_or_else(|e| panic!("{e}"));
    let msgs: Vec<String> = th.skipped.iter().map(|d| th.render(d)).collect();
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    msgs[0].clone()
}

#[test]
fn misplaced_skolem_variables_are_rejected() {
    // in a pattern
    let m = skipped(r"bad { \skolemVar c: int; \find(f(c)) \replacewith(zero) }");
    assert!(m.contains("SkolemInPattern"), "{m}");
    // without a proper sort
    let m = skipped(r"bad { \skolemVar c: Formula; \find(f(zero)) \replacewith(zero) }");
    assert!(m.contains("needs a sort"), "{m}");
    let m = skipped(r"bad { \skolemVar c: Any; \find(f(zero)) \replacewith(zero) }");
    assert!(m.contains("needs a sort"), "{m}");
    // only `definitional` is a modifier
    let e = load_rule(r"bad { \skolemVar[fresh] c: int; \find(f(zero)) \replacewith(c) }")
        .unwrap_err()
        .to_string();
    assert!(e.contains("unknown \\skolemVar modifier"), "{e}");
}

/// `std::FOL` with predicates and a problem.
fn fol_problem(seq: &str) -> Theory {
    let text = format!(
        "\\theory Q {{ \\use std::Prop::*; \\use std::FOL::*; \\predicates {{ p; q(Any); }} }}\n\
         \\problem {{ \\use std::Prop::*; \\use std::FOL::*; \\use Q::*; {seq} }}"
    );
    Theory::load_text("Q.dale", text).unwrap_or_else(|e| panic!("{e}"))
}

/// The terms where `rule` matches in the formulas of the problem.
fn matches_of(th: &Theory, rule: &str) -> Vec<String> {
    let rule = &th.rules[th.rule_named(rule).unwrap() as usize];
    let seq = th.problem.clone().unwrap();
    let mut out = Vec::new();
    for &f in seq.antecedent().iter().chain(seq.succedent().iter()) {
        SubtermWalk::default().walk(&th.pool, f, |t, _| {
            let mut b = Bindings::new(rule);
            let _ = match_term(&th.pool, rule, &seq, t, &mut b, &mut |_| {
                out.push(show(th, t));
                ControlFlow::Break(())
            });
            true
        });
    }
    out
}

#[test]
fn unused_quantifiers_need_not_free_in() {
    let th =
        fol_problem("==> all<Any>(p), exists<Any>(q(var(0))), all<Any>(exists<Any>(q(var(1))))");
    let r = &th.rules[th.rule_named("all_unused").unwrap() as usize];
    let [Cond::NoFreeVar { index: 0, .. }] = r.conds() else {
        panic!("{:?}", r.conds())
    };
    // only quantifiers whose variable is unused match: the inner `exists` uses the outer
    // variable, not its own
    assert_eq!(matches_of(&th, "all_unused"), ["all<Any>(p)"]);
    assert_eq!(
        matches_of(&th, "ex_unused"),
        ["exists<Any>(q(var<Any>[1]))"]
    );
}

#[test]
fn not_free_in_with_a_binder_index() {
    // `b` is under two binders; index 1 is the outer one
    let th = load_rule(
        r"outer { \schemaVar b: Formula;
                  \find(all<int>(all<int>(b)))
                  \varcond(\notFreeIn(b, 1))
                  \replacewith(all<int>(all<int>(b))) }",
    )
    .unwrap_or_else(|e| panic!("{e}"));
    assert!(th.skipped.is_empty(), "{:?}", th.skipped);
    let r = &th.rules[th.rule_named("outer").unwrap() as usize];
    assert!(matches!(r.conds(), [Cond::NoFreeVar { index: 1, .. }]));
    // a schema variable that no pattern binds, or not a schema variable at all
    let m = skipped(
        r"bad { \schemaVar b: Formula; \find(le(zero, zero)) \varcond(\notFreeIn(b)) \replacewith(b) }",
    );
    assert!(m.contains("UnboundInCond"), "{m}");
    let m = skipped(
        r"bad { \schemaVar b: Formula; \find(all<int>(b)) \varcond(\notFreeIn(zero)) \replacewith(b) }",
    );
    assert!(m.contains("needs a schema variable"), "{m}");
    // a binder that is not there: `t` has no binder around it, `b` only one
    let m = skipped(
        r"bad { \schemaVar t: int; \find(le(t, zero)) \varcond(\notFreeIn(t)) \replacewith(le(t, zero)) }",
    );
    assert!(m.contains("CondBinderMissing"), "{m}");
    let m = skipped(
        r"bad { \schemaVar b: Formula; \find(all<int>(b)) \varcond(\notFreeIn(b, 1)) \replacewith(b) }",
    );
    assert!(m.contains("CondBinderMissing"), "{m}");
}

#[test]
fn sort_variables_are_rule_local() {
    // `S` of `allRight` is not visible in another rule
    let e = load_rule(r"bad { \schemaVar t: S; \find(f(t)) \replacewith(t) }")
        .unwrap_err()
        .to_string();
    assert!(e.contains("S"), "{e}");
    // a sort variable is a whole generic argument, not part of a sort
    let th = load_rule(
        r"ok { \sortVar T; \schemaVar b: Formula; \find(all<T>(b)) \replacewith(all<T>(b)) }",
    )
    .unwrap_or_else(|e| panic!("{e}"));
    assert!(th.skipped.is_empty(), "{:?}", th.skipped);
}
