//! Tests of the cost compiler and evaluator: one or more per builtin, on a probe ruleset and a
//! probe rule added to the standard library's `Prop`.

use dale_logic::{PosInOccurrence, RuleIndex, Sequent};
use dale_theory::Theory;

use super::*;
use crate::candidate::Env;
use crate::history::{FindAt, History, StepRecord};
use crate::rebuild::all_candidates;

#[path = "../../dale-theory/tests/common/mod.rs"]
mod common;

use common::prop_problem_with as load;

/// A theory with the `\costs` items `costs`, the ruleset `probe` (header and body as given, e.g.
/// `probe { 1 }`) and the rule `probeRule` (`rule` is its body without `\rulesets`, which is
/// `\rulesets(<refs>)`).
fn probe_theory(costs: &str, rulesets: &str, rule: &str, refs: &str, seq: &str) -> Theory {
    load(
        &format!(
            "\\costs {{ {costs} }}\n\\rulesets {{ {rulesets} }}\n\\rules {{ probeRule {{ {rule} \\rulesets({refs}) }} }}"
        ),
        seq,
    )
}

/// A model that makes every match of `rule` a candidate, at cost 0.
struct All(RuleId);

impl CostModel for All {
    fn is_automatic(&self, rule: RuleId) -> bool {
        rule == self.0
    }
    fn cost(&self, _: &CostCtx<'_>) -> Cost {
        Cost::ZERO
    }
}

/// Every match of `probeRule` in the problem, as `"<find> = <cost>"`, sorted.
fn costs_of(th: &Theory) -> Vec<String> {
    rule_costs(th, "probeRule")
}

/// Every match of the rule `name` in the problem, as `"<find> = <cost>"`, sorted.
fn rule_costs(th: &Theory, name: &str) -> Vec<String> {
    let model = CompiledCosts::new(th);
    let rule = th.rule_named(name).expect(name);
    let seq: Sequent = th.problem.clone().expect("a problem");
    let all = All(rule);
    let index = RuleIndex::build_filtered(&th.pool, &th.rules, |r| r == rule);
    let env = Env {
        pool: &th.pool,
        rules: &th.rules,
        index: &index,
        costs: &all,
        age_weight: 0,
    };
    let births = [
        vec![0; seq.antecedent().len()],
        vec![0; seq.succedent().len()],
    ];
    let mut out: Vec<String> = all_candidates(&env, &seq, &births, &History::default())
        .iter()
        .map(|c| {
            let cost = model.cost(&CostCtx {
                pool: &th.pool,
                rule_id: rule,
                rule: &th.rules[rule as usize],
                seq: &seq,
                find: c.find.as_ref(),
                bindings: &c.bindings,
                hist: Some(&History::default()),
            });
            let at = match &c.find {
                Some(p) => describe(th, &seq, p),
                None => {
                    let (s, i) = c.bindings.matched()[0];
                    let t = seq.get(s, i as usize).unwrap();
                    format!("{}", th.pool.show_term(th.names(), t))
                }
            };
            format!("{at} = {cost}")
        })
        .collect();
    out.sort();
    out
}

fn describe(th: &Theory, seq: &Sequent, p: &PosInOccurrence) -> String {
    let t = p.sub_term(&th.pool, seq).unwrap();
    let side = if p.side == dale_logic::Side::Antecedent {
        "A"
    } else {
        "S"
    };
    format!(
        "{side}{}{:?} {}",
        p.index,
        p.term_pos.as_slice(),
        th.pool.show_term(th.names(), t)
    )
}

/// The cost of `probeRule` when it does not depend on the candidate.
fn const_cost(th: &Theory) -> Option<Cost> {
    CompiledCosts::new(th).const_cost(th.rule_named("probeRule").unwrap())
}

const SEQ_FIND: &str = "\\find(==> p0) \\replacewith(==> p1)";

/// A constant cost expression on a sequent-find rule.
fn constant(expr: &str) -> Option<Cost> {
    const_cost(&probe_theory(
        "",
        &format!("probe {{ {expr} }}"),
        SEQ_FIND,
        "probe",
        "==> p0",
    ))
}

#[test]
fn constants_and_arithmetic_fold() {
    // `CLOSE` and `DECOMPOSE` are constants of the theory `Prop`
    assert_eq!(constant("CLOSE + 3 * 2 - 1"), Some(Cost(-14995)));
    assert_eq!(constant("-(2 + 3)"), Some(Cost(-5)));
    assert_eq!(
        constant("if 1 < 2 && !(3 >= 4) { 7 } else { 8 }"),
        Some(Cost(7))
    );
    assert_eq!(
        constant("if 1 == 1 || 0 > 1 { 1 } else { 2 }"),
        Some(Cost(1))
    );
    assert_eq!(constant("DECOMPOSE * 2"), Some(Cost(-14000)));
    // `top` absorbs: the rule is not automatic
    assert_eq!(constant("top + -5"), None);
    assert_eq!(constant("top"), None);
    assert_eq!(constant("if top > 1000000 { 3 } else { 4 }"), Some(Cost(3)));
}

#[test]
fn scale_min_max_abs() {
    // truncation towards zero, as KeY's `(long) (coeff * value)`
    assert_eq!(constant("scale(-7, 1.5)"), Some(Cost(-10)));
    assert_eq!(constant("scale(7, 1.5)"), Some(Cost(10)));
    assert_eq!(constant("scale(top, 0.0)"), Some(Cost(0)));
    assert_eq!(constant("scale(top, 2.0)"), None);
    assert_eq!(constant("min(top, 3)"), Some(Cost(3)));
    assert_eq!(constant("max(-3, 2)"), Some(Cost(2)));
    assert_eq!(constant("max(top, 2)"), None);
    assert_eq!(constant("abs(-4)"), Some(Cost(4)));
}

#[test]
fn consts_fns_lets_and_parameters() {
    let th = probe_theory(
        "const BASE: Cost = -100; fn plus(a: Cost, b: Int) -> Cost { let c = a + b; c * 2 }",
        "probe(k: Int) { plus(BASE, k) + branch_count }",
        SEQ_FIND,
        "probe(7)",
        "==> p0",
    );
    // (-100 + 7) * 2 + 1 goal
    assert_eq!(const_cost(&th), Some(Cost(-185)));
}

#[test]
fn rulesets_add_up_and_extend_or_override() {
    let th = probe_theory(
        "",
        "probe { 10 } other { 5 }",
        SEQ_FIND,
        "probe, other",
        "==> p0",
    );
    assert_eq!(const_cost(&th), Some(Cost(15)));
    // `extend` adds to the ruleset, `override` replaces all before it; the theory `Prop` (used)
    // declares `alpha` as `DECOMPOSE` (-7000)
    let rules = "\\rules { probeRule { \\find(==> p0) \\replacewith(==> p1) \\rulesets(alpha) } }";
    let cost = |sets: &str| {
        let th = load(&format!("\\rulesets {{ {sets} }}\n{rules}"), "==> p0");
        const_cost(&th)
    };
    assert_eq!(cost("extend alpha { 3 }"), Some(Cost(-6997)));
    assert_eq!(
        cost("extend alpha { 3 } extend alpha { 4 }"),
        Some(Cost(-6993))
    );
    assert_eq!(
        cost("extend alpha { 3 } override alpha { 1 }"),
        Some(Cost(1))
    );
    assert_eq!(
        cost("override alpha { 1 } extend alpha { 2 }"),
        Some(Cost(3))
    );
}

/// A term-find rule `\find(b) \replacewith(b)` with the cost `expr`, on `seq`.
fn on_subterms(expr: &str, seq: &str) -> Vec<String> {
    costs_of(&probe_theory(
        "",
        &format!("probe {{ {expr} }}"),
        "\\schemaVar b: Formula; \\find(b) \\replacewith(b)",
        "probe",
        seq,
    ))
}

#[test]
fn find_position_builtins() {
    let got = on_subterms(
        "find_depth * 10 + if find_in_antec { 1000 } else { 0 } + if find_at_top_level { 5 } else { 0 }",
        "and(p0, not(p1)) ==> p2",
    );
    assert_eq!(
        got,
        [
            "A0[0] p0 = 1010",
            "A0[1, 0] p1 = 1020",
            "A0[1] not(p1) = 1010",
            "A0[] and(p0, not(p1)) = 1005",
            "S0[] p2 = 5",
        ]
    );
}

#[test]
fn directly_below_op_at_idx() {
    let got = on_subterms(
        "(if directly_below_op_at_idx(and, 1) { 1 } else { 0 }) + (if directly_below_op_at_idx(imp, -1) { 10 } else { 0 })",
        "==> and(p0, imp(p1, p2))",
    );
    assert_eq!(
        got,
        [
            "S0[0] p0 = 0",
            "S0[1, 0] p1 = 10",
            "S0[1, 1] p2 = 10",
            "S0[1] imp(p1, p2) = 1",
            "S0[] and(p0, imp(p1, p2)) = 0",
        ]
    );
}

#[test]
fn count_max_d_path() {
    // the whole formula counts, in the polarity of its side
    let c = |seq: &str| {
        costs_of(&probe_theory(
            "",
            "probe { count_max_d_path(not, and, or, imp, equiv) }",
            "\\schemaVar b: Formula; \\find(b) \\replacewith(b)",
            "probe",
            seq,
        ))
        .into_iter()
        .filter(|s| s.contains("[]"))
        .collect::<Vec<_>>()
    };
    assert_eq!(
        c("==> and(p0, or(p1, p2))"),
        ["S0[] and(p0, or(p1, p2)) = 2"]
    );
    assert_eq!(
        c("and(p0, or(p1, p2)) ==>"),
        ["A0[] and(p0, or(p1, p2)) = 2"]
    );
    assert_eq!(c("==> or(p0, or(p1, p2))"), ["S0[] or(p0, or(p1, p2)) = 1"]);
    assert_eq!(c("or(p0, or(p1, p2)) ==>"), ["A0[] or(p0, or(p1, p2)) = 3"]);
    assert_eq!(
        c("==> imp(p0, and(p1, p2))"),
        ["S0[] imp(p0, and(p1, p2)) = 2"]
    );
    assert_eq!(
        c("imp(p0, and(p1, p2)) ==>"),
        ["A0[] imp(p0, and(p1, p2)) = 2"]
    );
    assert_eq!(
        c("==> equiv(p0, and(p1, p2))"),
        ["S0[] equiv(p0, and(p1, p2)) = 3"]
    );
    assert_eq!(c("==> not(and(p0, p1))"), ["S0[] not(and(p0, p1)) = 1"]);
    // the same for every position in the formula
    let all = costs_of(&probe_theory(
        "",
        "probe { count_max_d_path(not, and, or, imp, equiv) }",
        "\\schemaVar b: Formula; \\find(b) \\replacewith(b)",
        "probe",
        "==> and(p0, p1)",
    ));
    assert!(all.iter().all(|s| s.ends_with("= 2")), "{all:?}");
    // the connectives are what the theory says they are: here `and` and `or` swap their roles,
    // and `imp` is no connective (a binary `equiv` stands in for it), so it counts 1
    let swapped = |seq: &str| {
        costs_of(&probe_theory(
            "",
            "probe { count_max_d_path(not, or, and, equiv, equiv) }",
            "\\schemaVar b: Formula; \\find(b) \\replacewith(b)",
            "probe",
            seq,
        ))
        .into_iter()
        .filter(|s| s.contains("[]"))
        .collect::<Vec<_>>()
    };
    assert_eq!(
        swapped("==> and(p0, or(p1, p2))"),
        ["S0[] and(p0, or(p1, p2)) = 2"]
    );
    assert_eq!(
        swapped("==> or(p0, or(p1, p2))"),
        ["S0[] or(p0, or(p1, p2)) = 3"]
    );
    assert_eq!(
        swapped("==> imp(p0, and(p1, p2))"),
        ["S0[] imp(p0, and(p1, p2)) = 1"]
    );
    // a theory function can name the connectives once (`max_d_path` of `Prop`)
    let all = costs_of(&probe_theory(
        "",
        "probe { max_d_path() }",
        "\\schemaVar b: Formula; \\find(b) \\replacewith(b)",
        "probe",
        "==> or(p0, or(p1, p2))",
    ));
    assert!(all.iter().all(|s| s.ends_with("= 1")), "{all:?}");
}

/// The value of `expr` for the find at the top of each formula of `seq`.
fn on_formulas(expr: &str, seq: &str) -> Vec<String> {
    on_subterms(expr, seq)
        .into_iter()
        .filter(|s| s.contains("[]"))
        .collect()
}

#[test]
fn count_pos_d_path() {
    let c = |seq: &str| on_formulas("count_pos_d_path(not, and, or, imp, equiv)", seq);
    // an atom is a positive literal in the antecedent only
    assert_eq!(c("p0 ==> p1"), ["A0[] p0 = 1", "S0[] p1 = 0"]);
    assert_eq!(
        c("not(p0) ==> not(p1)"),
        ["A0[] not(p0) = 0", "S0[] not(p1) = 1"]
    );
    assert_eq!(
        c("and(p0, or(p1, p2)) ==> and(p0, or(p1, p2))"),
        [
            "A0[] and(p0, or(p1, p2)) = 2",
            "S0[] and(p0, or(p1, p2)) = 0"
        ]
    );
    // `imp(not(p0), p1)` in the succedent: `p0` and `p1` both end up in the succedent
    assert_eq!(
        c("imp(p0, p1) ==> imp(not(p0), p1)"),
        ["A0[] imp(p0, p1) = 1", "S0[] imp(not(p0), p1) = 0"]
    );
    assert_eq!(c("equiv(p0, not(p1)) ==>"), ["A0[] equiv(p0, not(p1)) = 2"]);
}

#[test]
fn pure_pos_d_path() {
    let c = |seq: &str| {
        on_formulas(
            "if pure_pos_d_path(not, and, or, imp, equiv) { 1 } else { 0 }",
            seq,
        )
    };
    assert_eq!(c("p0 ==> p1"), ["A0[] p0 = 1", "S0[] p1 = 0"]);
    assert_eq!(
        c("not(p0) ==> not(p1)"),
        ["A0[] not(p0) = 0", "S0[] not(p1) = 1"]
    );
    // `or` in the antecedent: every branch has to be positive
    assert_eq!(
        c("or(p0, p1), or(p0, not(p1)) ==>"),
        ["A0[] or(p0, p1) = 1", "A1[] or(p0, not(p1)) = 0"]
    );
    // in the succedent (KeY's `positive` polarity) `and` needs both, `or` one
    assert_eq!(
        c("==> and(p0, not(p1)), and(not(p0), not(p1)), or(p0, not(p1))"),
        [
            "S0[] and(p0, not(p1)) = 0",
            "S1[] and(not(p0), not(p1)) = 1",
            "S2[] or(p0, not(p1)) = 1"
        ]
    );
    // the branch `==> p0` of `imp(p0, p1) ==>` is not positive
    assert_eq!(
        c("imp(p0, p1), imp(not(p0), p1) ==>"),
        ["A0[] imp(p0, p1) = 0", "A1[] imp(not(p0), p1) = 1"]
    );
}

#[test]
fn cut_positions() {
    // the formula and everything below the branching connectives (and `not`)
    let c = |seq: &str| on_formulas("sum(t in cut_positions(not, and, or, imp): 1)", seq);
    assert_eq!(
        c("or(p0, and(p1, p2)) ==> or(p0, and(p1, p2))"),
        [
            "A0[] or(p0, and(p1, p2)) = 3",
            "S0[] or(p0, and(p1, p2)) = 1"
        ]
    );
    assert_eq!(
        c("imp(not(p0), p1) ==> and(not(or(p0, p1)), p2)"),
        [
            "A0[] imp(not(p0), p1) = 4",
            "S0[] and(not(or(p0, p1)), p2) = 6"
        ]
    );
    // the generator ranges over the whole find formula wherever the find is
    let all = on_subterms(
        "sum(t in cut_positions(not, and, or, imp): if is_atom(t, not, and, or, imp) { 1 } else { 0 })",
        "or(p0, and(p1, p2)) ==>",
    );
    assert!(all.iter().all(|s| s.ends_with("= 1")), "{all:?}");
}

#[test]
fn allowed_cut_position() {
    let got = on_subterms(
        "if allowed_cut_position(not, and, or, imp) { 1 } else { 0 }",
        "or(p0, and(p1, p2)) ==> imp(p0, p1), and(not(p0), p1)",
    );
    assert_eq!(
        got,
        [
            "A0[0] p0 = 1",
            "A0[1, 0] p1 = 0",
            "A0[1, 1] p2 = 0",
            "A0[1] and(p1, p2) = 1",
            "A0[] or(p0, and(p1, p2)) = 1",
            "S0[0] p0 = 0",
            "S0[1] p1 = 0",
            "S0[] imp(p0, p1) = 1",
            "S1[0, 0] p0 = 1",
            "S1[0] not(p0) = 1",
            "S1[1] p1 = 1",
            "S1[] and(not(p0), p1) = 1",
        ]
    );
}

#[test]
fn assumes_builtins() {
    let got = costs_of(&probe_theory(
        "",
        "probe { (if matched_assumes { 1 } else { 0 }) + (if different_assumes_and_find { 10 } else { 20 }) + (if eq(assumes(0), find) { 100 } else { 0 }) }",
        "\\schemaVar b: Formula; \\assumes(b ==>) \\find(b) \\replacewith(true)",
        "probe",
        "p0, and(p0, p1) ==> p0",
    ));
    // `p1` matches no `\assumes` formula, so it is no candidate
    assert_eq!(
        got,
        [
            // the find is the assumes formula itself
            "A0[] p0 = 121",
            "A1[0] p0 = 111",
            "A1[] and(p0, p1) = 121",
            "S0[] p0 = 111",
        ]
    );
}

#[test]
fn different_replacewith_and_find() {
    let got = costs_of(&probe_theory(
        "",
        "probe { if different_replacewith_and_find { 1 } else { 2 } }",
        "\\schemaVar b: Formula; \\find(b) \\replacewith(true)",
        "probe",
        "true ==> and(true, p0)",
    ));
    assert_eq!(
        got,
        [
            "A0[] true = 2",
            "S0[0] true = 2",
            "S0[1] p0 = 1",
            "S0[] and(true, p0) = 1",
        ]
    );
    // a template with schema variables: `and(b, c)` rewritten to `and(b, c)` is no change
    let got = costs_of(&probe_theory(
        "",
        "probe { if different_replacewith_and_find { 1 } else { 2 } }",
        "\\schemaVar b: Formula; \\schemaVar c: Formula; \\find(and(b, c)) \\replacewith(and(b, c))",
        "probe",
        "==> and(p0, p1)",
    ));
    assert_eq!(got, ["S0[] and(p0, p1) = 2"]);
    // rules without a term rewrite always differ
    assert_eq!(
        const_cost(&probe_theory(
            "",
            "probe { if different_replacewith_and_find { 1 } else { 2 } }",
            SEQ_FIND,
            "probe",
            "==> p0",
        )),
        Some(Cost(1))
    );
}

#[test]
fn term_builtins_and_schema_variable_arguments() {
    let got = costs_of(&probe_theory(
        "",
        "probe(t: Term<Formula>) { \
           (if is_atom(t, not, and, or, imp, equiv) { 1 } else { 0 }) \
         + (if is_literal(t, not, and, or, imp, equiv) { 10 } else { 0 }) \
         + (if has_op(t, not) { 100 } else { 0 }) \
         + (if contains(sub(find, 1), sub(t, 0)) { 1000 } else { 0 }) \
         + (if eq(inst(t), sub(find, 0)) { 10000 } else { 0 }) \
         + (if is_instantiated(t) { 100000 } else { 0 }) }",
        "\\schemaVar b: Formula; \\schemaVar c: Formula; \\find(or(b, c)) \\replacewith(c)",
        "probe(b)",
        "==> or(not(p1), p0), or(and(p0, p2), not(p0))",
    ));
    assert_eq!(
        got,
        [
            // b = not(p1): a literal with `not`; `p0` does not contain `p1`
            "S0[] or(not(p1), p0) = 110110",
            // b = and(p0, p2): neither atom nor literal; `not(p0)` contains `p0`
            "S1[] or(and(p0, p2), not(p0)) = 111000",
        ]
    );
    // `sub` out of range is an error: the candidate gets `top`
    let got = on_subterms(
        "if eq(sub(find, 2), find) { 1 } else { 2 }",
        "==> and(p0, p1)",
    );
    assert!(got.iter().all(|s| s.ends_with("= top")), "{got:?}");
}

#[test]
fn sums_and_quantified_conditions() {
    let got = on_subterms(
        "sum(x in sub_terms(find): if is_atom(x, not, and) { 1 } else { 10 })",
        "==> and(p0, not(p1))",
    );
    assert_eq!(
        got,
        [
            "S0[0] p0 = 0",
            "S0[1, 0] p1 = 0",
            "S0[1] not(p1) = 1",
            "S0[] and(p0, not(p1)) = 11",
        ]
    );
    let got = on_subterms(
        "(if any(x in super_terms(find): has_op(x, not)) { 1 } else { 0 }) + (if all(x in super_terms(find): has_op(x, and)) { 10 } else { 0 })",
        "==> and(p0, not(p1))",
    );
    assert_eq!(
        got,
        [
            "S0[0] p0 = 10",
            "S0[1, 0] p1 = 1",
            "S0[1] not(p1) = 10",
            // no terms above: `any` is false, `all` true
            "S0[] and(p0, not(p1)) = 10",
        ]
    );
}

#[test]
fn binders_are_absent_in_propositional_formulas() {
    let got = on_subterms(
        "(if below_binder { 1 } else { 0 }) + (if not_below_quantifier { 10 } else { 0 })",
        "==> not(p0)",
    );
    assert_eq!(got, ["S0[0] p0 = 10", "S0[] not(p0) = 10"]);
}

#[test]
fn unsupported_builtins_make_rules_manual_with_a_message() {
    for (sets, what) in [
        (
            "probe { if no_self_application { 1 } else { 0 } }",
            "`no_self_application`",
        ),
        (
            "probe { sum(x in relevant_formulas(find): 1) }",
            "`relevant_formulas`",
        ),
    ] {
        let th = probe_theory(
            "",
            sets,
            "\\schemaVar b: Formula; \\find(b) \\replacewith(b)",
            "probe",
            "==> p0",
        );
        let m = CompiledCosts::new(&th);
        assert!(
            !m.is_automatic(th.rule_named("probeRule").unwrap()),
            "{sets}"
        );
        assert_eq!(m.diags().len(), 1, "{sets}");
        assert!(
            m.diags()[0].message.contains(what),
            "{}",
            m.diags()[0].message
        );
    }
    // an unsupported builtin in a branch that folds away does not matter
    let th = probe_theory(
        "",
        "probe { if branch_count > 5 { count_occurrences(find) } else { 3 } }",
        SEQ_FIND,
        "probe",
        "==> p0",
    );
    assert_eq!(const_cost(&th), Some(Cost(3)));
    assert!(CompiledCosts::new(&th).diags().is_empty());
}

#[test]
fn the_costs_of_rusty_dl() {
    let th = load("", "==> p0");
    let m = CompiledCosts::new(&th);
    assert!(m.diags().is_empty(), "{:?}", m.diags());
    let r = |n: &str| th.rule_named(n).unwrap();
    assert_eq!(m.const_cost(r("close")), Some(Cost(-15000)));
    assert_eq!(m.const_cost(r("closeFalse")), Some(Cost(-15000)));
    assert_eq!(m.const_cost(r("true_left")), Some(Cost(-11000)));
    assert_eq!(m.const_cost(r("notLeft")), Some(Cost(-7000)));
    assert!(!m.is_automatic(r("closeAntec")));
    assert!(!m.is_automatic(r("cut")));
    for n in ["impLeft", "andRight", "cut_direct"] {
        assert!(m.is_automatic(r(n)) && m.const_cost(r(n)).is_none(), "{n}");
    }
    for n in ["replace_known_left", "replace_known_right"] {
        assert!(m.is_automatic(r(n)) && m.const_cost(r(n)).is_none(), "{n}");
    }
}

#[test]
fn replace_known_costs() {
    let th = load("", "p0 ==> imp(p1, p0), and(p0, p2)");
    let m = CompiledCosts::new(&th);
    let rule = th.rule_named("replace_known_left").unwrap();
    let seq = th.problem.clone().unwrap();
    let all = All(rule);
    let index = RuleIndex::build_filtered(&th.pool, &th.rules, |r| r == rule);
    let env = Env {
        pool: &th.pool,
        rules: &th.rules,
        index: &index,
        costs: &all,
        age_weight: 0,
    };
    let births = [vec![0; 1], vec![0; 2]];
    let mut got: Vec<String> = all_candidates(&env, &seq, &births, &History::default())
        .iter()
        .map(|c| {
            let cost = m.cost(&CostCtx {
                pool: &th.pool,
                rule_id: rule,
                rule: &th.rules[rule as usize],
                seq: &seq,
                find: c.find.as_ref(),
                bindings: &c.bindings,
                hist: Some(&History::default()),
            });
            format!("{} = {cost}", describe(&th, &seq, c.find.as_ref().unwrap()))
        })
        .collect();
    got.sort();
    // REPLACE (-5000) + 10 * count_max_d_path; the assumes formula itself is excluded
    assert_eq!(
        got,
        ["A0[] p0 = top", "S0[1] p0 = -4990", "S1[0] p0 = -4980",]
    );
}

#[test]
fn beta_costs() {
    // An atom where splitting branches anyway: `cut_direct` on it instead.
    let th = load("", "or(p0, and(p1, p2)) ==> and(p0, p1)");
    assert_eq!(rule_costs(&th, "orLeft"), ["or(p0, and(p1, p2)) = top"]);
    assert_eq!(rule_costs(&th, "andRight"), ["and(p0, p1) = top"]);
    // No such atom: 20 + (-200 for a pure positive branch) - 3 * pos_d_path + 10 * max_d_path
    let th = load(
        "",
        "or(and(p0, p1), and(p1, p2)) ==> and(or(p0, p1), or(p1, p2))",
    );
    // both branches `p0, p1 ==>` and `p1, p2 ==>` are positive: 20 - 200 - 6 + 20
    assert_eq!(
        rule_costs(&th, "orLeft"),
        ["or(and(p0, p1), and(p1, p2)) = -166"]
    );
    // `==> or(p0, p1)`, `==> or(p1, p2)`: no positive literal: 20 + 20
    assert_eq!(
        rule_costs(&th, "andRight"),
        ["and(or(p0, p1), or(p1, p2)) = 40"]
    );
}

#[test]
fn cut_direct_costs() {
    // Only atoms (not `true` / `false`) below the branching connectives, not at the top level.
    let th = load("", "or(p0, and(p1, true)) ==> p2, and(not(p0), or(p1, p2))");
    assert_eq!(
        rule_costs(&th, "cut_direct"),
        [
            "A0[0] p0 = 100",
            "A0[1, 0] p1 = top",
            "A0[1, 1] true = top",
            "A0[1] and(p1, true) = top",
            "A0[] or(p0, and(p1, true)) = top",
            "S0[] p2 = top",
            "S1[0, 0] p0 = 100",
            "S1[0] not(p0) = top",
            "S1[1, 0] p1 = top",
            "S1[1, 1] p2 = top",
            "S1[1] or(p1, p2) = top",
            "S1[] and(not(p0), or(p1, p2)) = top",
        ]
    );
}

#[test]
fn sequent_builtins() {
    let rule = "\\schemaVar b: Formula; \\find(b) \\replacewith(b)";
    let seq = "p0, and(p0, p1) ==> p0, p2";
    let th = probe_theory("", "probe { count_occurrences(find) }", rule, "probe", seq);
    assert!(CompiledCosts::new(&th).is_volatile(th.rule_named("probeRule").unwrap()));
    assert_eq!(
        costs_of(&th),
        [
            "A0[] p0 = 3",
            "A1[0] p0 = 3",
            "A1[1] p1 = 1",
            "A1[] and(p0, p1) = 1",
            "S0[] p0 = 3",
            "S1[] p2 = 1"
        ]
    );
    // the generators: 2 antecedent formulas, 2 succedent ones, 4 in all; atoms of the sequent
    let sums = "probe { 1000 * sum(f in antec_formulas(): 1) + 100 * sum(f in succ_formulas(): 1) \
                + 10 * sum(f in sequent_formulas(): 1) \
                + sum(f in sequent_formulas(): if is_atom(f, not, and, or, imp, equiv) { 1 } else { 0 }) }";
    let th = probe_theory("", sums, rule, "probe", seq);
    assert!(
        costs_of(&th).iter().all(|c| c.ends_with("= 2243")),
        "{:?}",
        costs_of(&th)
    );
    // a candidate-only cost is not volatile
    let th = probe_theory(
        "",
        "probe { count_max_d_path(not, and, or, imp, equiv) }",
        rule,
        "probe",
        seq,
    );
    assert!(!CompiledCosts::new(&th).is_volatile(th.rule_named("probeRule").unwrap()));
}

/// The guards against a history in which the candidate at `A0` (the formula `p0`) was applied.
#[test]
fn history_guards() {
    let rule = "\\schemaVar b: Formula; \\find(b) \\replacewith(b)";
    let seq: &str = "p0, and(p0, p1) ==> p0";
    for (guard, want) in [
        // the same find only
        (
            "no_duplicate_app",
            ["A0[] p0 = top", "A1[0] p0 = 1", "S0[] p0 = 1"],
        ),
        // the same: formulas are compared by their terms anyway
        (
            "eq_no_duplicate_app",
            ["A0[] p0 = top", "A1[0] p0 = 1", "S0[] p0 = 1"],
        ),
        // the same instantiation (`b` is `p0`) anywhere
        (
            "no_duplicate_app_mod_pos",
            ["A0[] p0 = top", "A1[0] p0 = top", "S0[] p0 = top"],
        ),
    ] {
        let th = probe_theory(
            "",
            &format!("probe {{ guard {guard}; 1 }}"),
            rule,
            "probe",
            seq,
        );
        let m = CompiledCosts::new(&th);
        let r = th.rule_named("probeRule").unwrap();
        assert!(m.is_volatile(r) && m.needs_history());
        let s: Sequent = th.problem.clone().unwrap();
        let all = All(r);
        let index = RuleIndex::build_filtered(&th.pool, &th.rules, |x| x == r);
        let env = Env {
            pool: &th.pool,
            rules: &th.rules,
            index: &index,
            costs: &all,
            age_weight: 0,
        };
        let births = [vec![0; 2], vec![0; 1]];
        let cands = all_candidates(&env, &s, &births, &History::default());
        let first = cands
            .iter()
            .find(|c| describe(&th, &s, c.find.as_ref().unwrap()) == "A0[] p0")
            .unwrap();
        let rule = &th.rules[r as usize];
        let hist = History::default().with(StepRecord {
            rule: r,
            find: FindAt::of(rule, &s, first.find.as_ref(), &first.bindings),
            inst: first.bindings.instantiation(),
        });
        let mut got: Vec<String> = cands
            .iter()
            .filter(|c| describe(&th, &s, c.find.as_ref().unwrap()).ends_with(" p0"))
            .map(|c| {
                let cost = m.cost(&CostCtx {
                    pool: &th.pool,
                    rule_id: r,
                    rule,
                    seq: &s,
                    find: c.find.as_ref(),
                    bindings: &c.bindings,
                    hist: Some(&hist),
                });
                format!("{} = {cost}", describe(&th, &s, c.find.as_ref().unwrap()))
            })
            .collect();
        got.sort();
        assert_eq!(got, want, "{guard}");
    }
}

/// `std::Bool` (with `std::Eq`), the constants `a`, `b`: `S` and `f(S) -> S`, and the problem
/// `seq`.
fn eq_problem(seq: &str) -> Theory {
    let text = format!(
        "\\theory T {{\n  \\use std::Prop::*;\n  \\use std::Eq::*;\n  \\use std::Bool::*;\n  \\sorts {{ S; }}\n  \\functions {{ a -> S; b -> S; f(S) -> S; c -> bool; }}\n  \\predicates {{ q(bool); }}\n}}\n\\problem {{\n  \\use std::Eq::*;\n  \\use std::Bool::*;\n  \\use T::*;\n  {seq}\n}}\n"
    );
    Theory::load_text("EqTest.dale", text).unwrap_or_else(|e| panic!("{e}"))
}

#[test]
fn equations_are_oriented_by_the_term_order() {
    let th = eq_problem("==> eq(a, f(a)), eq(f(a), a), eq(a, b), eq(b, a), eq(a, a)");
    assert!(CompiledCosts::new(&th).diags().is_empty());
    // swapped only if the left side is smaller (NORMALIZE = -5000); `a < b` by name
    assert_eq!(
        rule_costs(&th, "eq_symm"),
        [
            "S0[] eq(a, f(a)) = -5000",
            "S1[] eq(f(a), a) = top",
            "S2[] eq(a, b) = -5000",
            "S3[] eq(b, a) = top",
            "S4[] eq(a, a) = top",
        ]
    );
}

#[test]
fn equations_are_applied_from_the_bigger_side() {
    // `TRUE` is a literal, so it is smaller than `c`: `c` is rewritten (ORDERED_REWRITING), but
    // not inside the equation itself
    let th = eq_problem("==> eq(c, TRUE), q(c)");
    assert_eq!(
        rule_costs(&th, "apply_eq_bool_true"),
        ["S0[0] c = top", "S1[0] c = -4000"]
    );
    // `FALSE < TRUE`: `eq(TRUE, FALSE)` rewrites `TRUE`, `eq(FALSE, TRUE)` does not rewrite `FALSE`
    let th = eq_problem("==> eq(TRUE, FALSE), q(TRUE)");
    assert_eq!(
        rule_costs(&th, "apply_eq_bool_false"),
        ["S0[0] TRUE = top", "S1[0] TRUE = -4000"]
    );
    let th = eq_problem("==> eq(FALSE, TRUE), q(FALSE)");
    assert_eq!(
        rule_costs(&th, "apply_eq_bool_true"),
        ["S0[0] FALSE = top", "S1[0] FALSE = top"]
    );
}

/// [`probe_theory`] with `std::FOL` and `std::Eq`, the constants `c`, `d` and the predicate `q`.
fn fol_probe(costs: &str, rulesets: &str, rule: &str, refs: &str, seq: &str) -> Theory {
    load(
        &format!(
            "\\use std::FOL::*; \\use std::Eq::*;\n\\functions {{ c -> Any; d -> Any; }}\n\\predicates {{ q(Any); }}\n\\costs {{ {costs} }}\n\\rulesets {{ {rulesets} }}\n\\rules {{ probeRule {{ {rule} \\rulesets({refs}) }} }}"
        ),
        &format!("\\use std::FOL::*; \\use std::Eq::*; {seq}"),
    )
}

/// The value of `expr` (with the `fn`s `costs`) at every formula subterm of `seq` where it is not 0.
fn fol_on_subterms(costs: &str, expr: &str, seq: &str) -> Vec<String> {
    let th = fol_probe(
        costs,
        &format!("probe {{ {expr} }}"),
        "\\schemaVar b: Formula; \\find(b) \\replacewith(b)",
        "probe",
        seq,
    );
    assert!(CompiledCosts::new(&th).diags().is_empty());
    costs_of(&th)
        .into_iter()
        .filter(|s| !s.ends_with(" = 0"))
        .collect()
}

/// KeY's clause shapes, written with `left_spine` and `matrix`.
const CLAUSE_FNS: &str = "
    fn t_lit(t: Term<Formula>) -> Bool { is_literal(t, not, and, or, imp, equiv) }
    fn t_clause(t: Term<Formula>) -> Bool { all(x in left_spine(t, or): t_lit(x)) }
    fn t_clause_set(t: Term<Formula>) -> Bool { all(x in left_spine(t, and): t_clause(x)) }";

#[test]
fn left_spine_and_matrix() {
    let got = fol_on_subterms(
        CLAUSE_FNS,
        "(if t_clause(find) { 1 } else { 0 }) + (if t_clause_set(find) { 10 } else { 0 }) \
         + (if t_clause_set(matrix(find)) { 100 } else { 0 }) + sum(x in left_spine(find, or): 1000)",
        "==> or(or(p0, not(p1)), p2), or(p0, or(p1, p2)), and(or(p0, p1), p2), \
         all<Any>(exists<Any>(and(p0, or(q(var(0)), q(var(1))))))",
    );
    assert_eq!(
        got,
        [
            // a left-nested disjunction of literals is a clause (set), the right-nested one not
            "S0[0, 0] p0 = 1111",
            "S0[0, 1, 0] p1 = 1111",
            "S0[0, 1] not(p1) = 1111",
            "S0[0] or(p0, not(p1)) = 2111",
            "S0[1] p2 = 1111",
            "S0[] or(or(p0, not(p1)), p2) = 3111",
            "S1[0] p0 = 1111",
            "S1[1, 0] p1 = 1111",
            "S1[1, 1] p2 = 1111",
            "S1[1] or(p1, p2) = 2111",
            "S1[] or(p0, or(p1, p2)) = 2000",
            "S2[0, 0] p0 = 1111",
            "S2[0, 1] p1 = 1111",
            "S2[0] or(p0, p1) = 2111",
            "S2[1] p2 = 1111",
            "S2[] and(or(p0, p1), p2) = 1110",
            // the matrix below the quantifier prefix is a clause set
            "S3[0, 0, 0] p0 = 1111",
            "S3[0, 0, 1, 0] q(var<Any>[0]) = 1111",
            "S3[0, 0, 1, 1] q(var<Any>[1]) = 1111",
            "S3[0, 0, 1] or(q(var<Any>[0]), q(var<Any>[1])) = 2111",
            "S3[0, 0] and(p0, or(q(var<Any>[0]), q(var<Any>[1]))) = 1110",
            "S3[0] exists<Any>(and(p0, or(q(var<Any>[0]), q(var<Any>[1])))) = 1100",
            "S3[] all<Any>(exists<Any>(and(p0, or(q(var<Any>[0]), q(var<Any>[1]))))) = 1100",
        ]
    );
}

#[test]
fn binder_prefix_counts_leading_quantifiers() {
    let got = fol_on_subterms(
        "",
        "binder_prefix(find)",
        "==> all<Any>(exists<Any>(and(p0, all<Any>(q(var(0)))))), p0",
    );
    assert_eq!(
        got,
        [
            // only the quantifiers on top count, not the one below `and`
            "S0[0, 0, 1] all<Any>(q(var<Any>[0])) = 1",
            "S0[0] exists<Any>(and(p0, all<Any>(q(var<Any>[0])))) = 1",
            "S0[] all<Any>(exists<Any>(and(p0, all<Any>(q(var<Any>[0]))))) = 2",
        ]
    );
}

#[test]
fn eliminable_and_splittable_quantifiers() {
    let got = fol_on_subterms(
        "",
        "(if eliminable_quantifier(find, all, exists, eq, not, and, or) { 1 } else { 0 }) \
         + (if splittable_quantified(find, all, exists, and, or) { 10 } else { 0 })",
        // 0, 1: fixed by an equation on every path (for `all`: a negated one), but not splittable
        // since both sides share the variable; 2, 3: splittable; 4: the outer quantifier has
        // another quantifier below, the inner one is fixed by `var(1)`
        "==> exists<Any>(and(eq(var(0), c), q(var(0)))), \
         all<Any>(or(not(eq(var(0), c)), q(var(0)))), \
         all<Any>(and(q(var(0)), q(c))), \
         exists<Any>(or(q(var(0)), q(var(0)))), \
         all<Any>(exists<Any>(and(eq(var(0), var(1)), q(var(0)))))",
    );
    assert_eq!(
        got,
        [
            // an `and` without a prefix shares no existential variable (KeY's analysis of a
            // subformula: variables bound outside count as universal)
            "S0[0] and(eq(var<Any>[0], c), q(var<Any>[0])) = 10",
            "S0[] exists<Any>(and(eq(var<Any>[0], c), q(var<Any>[0]))) = 1",
            "S1[] all<Any>(or(not(eq(var<Any>[0], c)), q(var<Any>[0]))) = 1",
            "S2[0] and(q(var<Any>[0]), q(c)) = 10",
            "S2[] all<Any>(and(q(var<Any>[0]), q(c))) = 10",
            "S3[] exists<Any>(or(q(var<Any>[0]), q(var<Any>[0]))) = 10",
            "S4[0, 0] and(eq(var<Any>[0], var<Any>[1]), q(var<Any>[0])) = 10",
            "S4[0] exists<Any>(and(eq(var<Any>[0], var<Any>[1]), q(var<Any>[0]))) = 1",
        ]
    );
    // an `eq` whose other side mentions the variable defines nothing; in the antecedent the
    // `or` of an `exists` is not splittable when the sides share a universal variable
    let got = fol_on_subterms(
        "",
        "(if eliminable_quantifier(find, all, exists, eq, not, and, or) { 1 } else { 0 }) \
         + (if splittable_quantified(find, all, exists, and, or) { 10 } else { 0 })",
        "exists<Any>(and(eq(var(0), var(0)), q(var(0)))), all<Any>(exists<Any>(or(q(var(1)), q(var(1))))) ==>",
    );
    assert_eq!(
        got,
        ["A0[0] and(eq(var<Any>[0], var<Any>[0]), q(var<Any>[0])) = 10"]
    );
}

#[test]
fn eliminable_quantifier_in_a_run_of_quantifiers() {
    // KeY's `swapQuantifiers` condition: the outer quantifier is eliminable, the inner is not
    let got = fol_on_subterms(
        "",
        "(if eliminable_quantifier(find, all, exists, eq, not, and, or) { 1 } else { 0 }) \
         + (if has_op(find, all) && eliminable_quantifier(sub(find, 0), all, exists, eq, not, and, or) { 10 } else { 0 })",
        "all<Any>(all<Any>(or(not(eq(var(1), c)), q(var(0))))), \
         all<Any>(all<Any>(or(not(eq(var(0), c)), q(var(1))))) ==>",
    );
    assert_eq!(
        got,
        [
            "A0[] all<Any>(all<Any>(or(not(eq(var<Any>[1], c)), q(var<Any>[0])))) = 1",
            "A1[0] all<Any>(or(not(eq(var<Any>[0], c)), q(var<Any>[1]))) = 1",
            "A1[] all<Any>(all<Any>(or(not(eq(var<Any>[0], c)), q(var<Any>[1])))) = 10",
        ]
    );
    let got = fol_on_subterms(
        CLAUSE_FNS,
        "if t_clause_set(matrix(find)) && eliminable_quantifier(find, all, exists, eq, not, and, or) \
            && !eliminable_quantifier(sub(find, 0), all, exists, eq, not, and, or) { 1 } else { 0 }",
        "all<Any>(all<Any>(or(not(eq(var(1), c)), q(var(0))))), \
         all<Any>(all<Any>(or(not(eq(var(0), c)), q(var(1))))) ==>",
    );
    assert_eq!(
        got,
        [
            "A0[] all<Any>(all<Any>(or(not(eq(var<Any>[1], c)), q(var<Any>[0])))) = 1",
            "A1[0] all<Any>(or(not(eq(var<Any>[0], c)), q(var<Any>[1]))) = 1",
        ]
    );
    let got = fol_on_subterms(
        "",
        "if is_qcs(find) && eliminable_quantifier(find, all, exists, eq, not, and, or) \
            && !eliminable_quantifier(sub(find, 0), all, exists, eq, not, and, or) { 1 } else { 0 }",
        "all<Any>(all<Any>(or(not(eq(var(1), c)), q(var(0))))), \
         all<Any>(all<Any>(or(not(eq(var(0), c)), q(var(1))))) ==>",
    );
    assert_eq!(
        got,
        [
            "A0[] all<Any>(all<Any>(or(not(eq(var<Any>[1], c)), q(var<Any>[0])))) = 1",
            "A1[0] all<Any>(or(not(eq(var<Any>[0], c)), q(var<Any>[1]))) = 1",
        ]
    );
}

/// The cost of a rule swapping `op(a, b)` when `order(b, a)` holds (KeY's `cnf_orComm` /
/// `cnf_andComm`), at every match.
fn swap_costs(op: &str, order: &str, seq: &str) -> Vec<String> {
    let th = fol_probe(
        "",
        &format!(
            "probe(l: Term<Formula>, r: Term<Formula>) {{ \
               if {order}(r, l, all, exists, eq, not, and, or) {{ 1 }} else {{ 0 }} }}"
        ),
        &format!(
            "\\schemaVar a: Formula; \\schemaVar b: Formula; \\find({op}(a, b)) \\replacewith({op}(b, a))"
        ),
        "probe(a, b)",
        seq,
    );
    assert!(CompiledCosts::new(&th).diags().is_empty());
    costs_of(&th)
}

#[test]
fn literals_smaller_than() {
    let c = |seq: &str| swap_costs("or", "literals_smaller_than", seq);
    // the term order without negations
    assert_eq!(
        c("==> or(q(d), q(c)), or(q(c), not(q(d)))"),
        ["S0[] or(q(d), q(c)) = 1", "S1[] or(q(c), not(q(d))) = 0"]
    );
    // literals with bound variables come before closed ones
    assert_eq!(
        c("==> all<Any>(or(q(c), q(var(0)))), all<Any>(or(q(var(0)), q(c)))"),
        [
            "S0[0] or(q(c), q(var<Any>[0])) = 1",
            "S1[0] or(q(var<Any>[0]), q(c)) = 0",
        ]
    );
    // an eliminable definition of the quantified variable comes last
    assert_eq!(
        c(
            "==> all<Any>(or(not(eq(var(0), c)), q(var(0)))), all<Any>(or(q(var(0)), not(eq(var(0), c))))"
        ),
        [
            "S0[0] or(not(eq(var<Any>[0], c)), q(var<Any>[0])) = 1",
            "S1[0] or(q(var<Any>[0]), not(eq(var<Any>[0], c))) = 0",
        ]
    );
    // every disjunct of one side against every one of the other
    assert_eq!(
        c("==> or(or(q(d), q(d)), q(c))"),
        [
            "S0[0] or(q(d), q(d)) = 0",
            "S0[] or(or(q(d), q(d)), q(c)) = 1"
        ]
    );
}

#[test]
fn clauses_smaller_than() {
    let c = |seq: &str| swap_costs("and", "clauses_smaller_than", seq);
    // literals before disjunctions, literals by the literal order
    assert_eq!(
        c("==> and(or(q(c), q(d)), q(d)), and(q(d), or(q(c), q(d))), and(q(d), q(c))"),
        [
            "S0[] and(or(q(c), q(d)), q(d)) = 1",
            "S1[] and(q(d), or(q(c), q(d))) = 0",
            "S2[] and(q(d), q(c)) = 1",
        ]
    );
}

/// A theory over `std::Int` with the `\costs` items `costs`, the ruleset `rulesets` and the rule
/// `probeRule` (see [`probe_theory`]), and the integer constants `x`, `y`, `z`.
fn int_probe(costs: &str, rulesets: &str, rule: &str, refs: &str, seq: &str) -> Theory {
    load(
        &format!(
            "\\use std::FOL::*; \\use std::Eq::*; \\use std::Int::*;\n\\functions {{ x -> int; y -> int; z -> int; }}\n\\predicates {{ p(int); }}\n\\costs {{ {costs} }}\n\\rulesets {{ {rulesets} }}\n\\rules {{ probeRule {{ {rule} \\rulesets({refs}) }} }}"
        ),
        &format!("\\use std::FOL::*; \\use std::Eq::*; \\use std::Int::*; {seq}"),
    )
}

/// The value of `expr` at every integer equation `eq(a, b)` of `seq` (with `a` and `b` bound).
fn on_int_equations(expr: &str, seq: &str) -> Vec<String> {
    let th = int_probe(
        "",
        &format!("probe(a: Term<int>, b: Term<int>) {{ {expr} }}"),
        "\\schemaVar a: int; \\schemaVar b: int; \\find(eq(a, b)) \\replacewith(eq(a, b))",
        "probe(a, b)",
        seq,
    );
    assert!(CompiledCosts::new(&th).diags().is_empty());
    costs_of(&th)
}

#[test]
fn contains_product() {
    let got = on_int_equations(
        "if contains_product(a) { 1 } else { 0 }",
        "==> eq(x, x), eq(mul(x, y), x), eq(mul(x, Z(_3(num))), x), eq(mul(Z(_3(num)), x), x),
             eq(add(z, mul(mul(x, y), Z(_3(num)))), x), eq(sub(x, mul(y, y)), x)",
    );
    let ones: Vec<bool> = got.iter().map(|s| s.ends_with("= 1")).collect();
    assert_eq!(ones, [false, true, false, false, true, true], "{got:?}");
}

#[test]
fn integer_shapes() {
    // monomial 1, polynomial 10, atom 100, literal 1000, negative literal 10000, zero 100000,
    // one 1000000
    let got = on_int_equations(
        "(if is_monomial(a) { 1 } else { 0 }) + (if is_polynomial(a) { 10 } else { 0 })
         + (if is_int_atom(a) { 100 } else { 0 }) + (if is_int_literal(a) { 1000 } else { 0 })
         + (if is_neg_literal(a) { 10000 } else { 0 })
         + (if is_zero_literal(a) { 100000 } else { 0 })
         + (if is_one_literal(a) { 1000000 } else { 0 })",
        "==> eq(x, x), eq(mul(mul(x, y), Z(_3(num))), x), eq(mul(Z(_3(num)), x), x),
             eq(mul(x, add(y, z)), x), eq(add(add(mul(x, y), z), Z(_2(num))), x),
             eq(add(x, add(y, z)), x), eq(Z(negLit(_1(num))), x), eq(Z(_0(num)), x),
             eq(Z(_1(num)), x), eq(Z(_1(_1(num))), x), eq(sub(x, y), x)",
    );
    assert_eq!(
        got,
        [
            "S0[] eq(x, x) = 111",
            // `sub` is an atom: the normalisation removes it first
            "S10[] eq(sub(x, y), x) = 111",
            "S1[] eq(mul(mul(x, y), Z(_3(num))), x) = 11",
            "S2[] eq(mul(Z(_3(num)), x), x) = 0",
            "S3[] eq(mul(x, add(y, z)), x) = 0",
            "S4[] eq(add(add(mul(x, y), z), Z(_2(num))), x) = 10",
            "S5[] eq(add(x, add(y, z)), x) = 0",
            "S6[] eq(Z(negLit(_1(num))), x) = 11111",
            "S7[] eq(Z(_0(num)), x) = 101111",
            "S8[] eq(Z(_1(num)), x) = 1001111",
            "S9[] eq(Z(_1(_1(num))), x) = 1111",
        ]
    );
}

#[test]
fn monomial_and_atom_orders() {
    // monomials_smaller_than(a, b) 1, (b, a) 10, atoms_smaller_than(a, b) 100, (b, a) 1000
    let got = on_int_equations(
        "(if monomials_smaller_than(a, b) { 1 } else { 0 })
         + (if monomials_smaller_than(b, a) { 10 } else { 0 })
         + (if atoms_smaller_than(a, b) { 100 } else { 0 })
         + (if atoms_smaller_than(b, a) { 1000 } else { 0 })",
        "==> eq(x, mul(x, y)), eq(Z(_3(num)), x), eq(add(Z(_3(num)), x), mul(y, Z(_2(num)))),
             eq(x, x), eq(Z(_2(num)), Z(_3(num)))",
    );
    assert_eq!(
        got,
        [
            // degree first; literal summands and coefficients are left out
            "S0[] eq(x, mul(x, y)) = 1",
            // no monomials on the left: smaller than any; a literal is the smallest atom
            "S1[] eq(Z(_3(num)), x) = 101",
            // `x` is smaller than `y` (by name); a sum is one atom, not smaller than a literal
            "S2[] eq(add(Z(_3(num)), x), mul(y, Z(_2(num)))) = 1",
            "S3[] eq(x, x) = 0",
            // no monomials at all; the literals by the term order
            "S4[] eq(Z(_2(num)), Z(_3(num))) = 100",
        ]
    );
}

#[test]
fn polynomial_values_and_monomial_division() {
    // poly_lt(a, b) 1, poly_leq(a, b) 10, poly_eq(a, b) 100, poly_eq(a, b, 1, 1, -1) 1000,
    // poly_eq(a, b, 2, 1) 10000, monomial_reducible(a, b) 100000,
    // monomials_coprime(a, b) 1000000
    let got = on_int_equations(
        "(if poly_lt(a, b) { 1 } else { 0 }) + (if poly_leq(a, b) { 10 } else { 0 })
         + (if poly_eq(a, b) { 100 } else { 0 }) + (if poly_eq(a, b, 1, 1, -1) { 1000 } else { 0 })
         + (if poly_eq(a, b, 2, 1) { 10000 } else { 0 })
         + (if monomial_reducible(a, b) { 100000 } else { 0 })
         + (if monomials_coprime(a, b) { 1000000 } else { 0 })",
        "==> eq(add(x, Z(_1(num))), add(Z(_2(num)), x)), eq(add(x, y), add(y, x)),
             eq(x, mul(x, Z(_2(num)))), eq(mul(x, y), x), eq(x, mul(x, y)), eq(mul(x, y), z),
             eq(add(x, y), add(x, z))",
    );
    assert_eq!(
        got,
        [
            // a sum is one part of a monomial
            "S0[] eq(add(x, Z(_1(num))), add(Z(_2(num)), x)) = 1001011",
            "S1[] eq(add(x, y), add(y, x)) = 1000110",
            // 1 cannot be reduced by 2 (KeY's order on coefficients: 1 - 2 = -1 is not smaller)
            "S2[] eq(x, mul(x, Z(_2(num)))) = 10000",
            "S3[] eq(mul(x, y), x) = 100000",
            "S4[] eq(x, mul(x, y)) = 0",
            "S5[] eq(mul(x, y), z) = 1000000",
            "S6[] eq(add(x, y), add(x, z)) = 1000000",
        ]
    );
}

#[test]
fn term_builders_of_computed_instances() {
    let mut th = int_probe(
        "",
        "probe { 0 }",
        "\\schemaVar b: Formula; \\find(b) \\replacewith(b)",
        "probe",
        "==> eq(mul(x, Z(_6(num))), add(mul(y, Z(_9(num))), Z(_4(num)))),
             eq(Z(_3(num)), add(mul(y, Z(_9(num))), Z(negLit(_4(num))))),
             eq(mul(mul(x, y), Z(_6(num))), mul(x, Z(_2(num))))",
    );
    let seq: Sequent = th.problem.clone().unwrap();
    let f: Vec<TermIdx> = seq.succedent().to_vec();
    let names = th.names();
    let pool = &mut th.pool;
    let side = |p: &TermPool, f: TermIdx, i: usize| p.subs_of(f)[i];
    let (m, p) = (side(pool, f[0], 0), side(pool, f[0], 1));
    let (three, q) = (side(pool, f[1], 0), side(pool, f[1], 1));
    let g = pool.coeff_gcd(m, p);
    let got = |pool: &TermPool, t: Option<TermIdx>| pool.show_term(names, t.unwrap()).to_string();
    // the constant 4 does not count
    assert_eq!(got(pool, g), "Z(_3(num))");
    let down = pool.divide_polynomial(three, p, Rounding::Down);
    assert_eq!(got(pool, down), "add(mul(y, Z(_3(num))), Z(_1(num)))");
    let up = pool.divide_polynomial(three, p, Rounding::Up);
    assert_eq!(got(pool, up), "add(mul(y, Z(_3(num))), Z(_2(num)))");
    let down = pool.divide_polynomial(three, q, Rounding::Down);
    assert_eq!(
        got(pool, down),
        "add(mul(y, Z(_3(num))), Z(negLit(_2(num))))"
    );
    let up = pool.divide_polynomial(three, q, Rounding::Up);
    assert_eq!(got(pool, up), "add(mul(y, Z(_3(num))), Z(negLit(_1(num))))");
    // the smallest remainder: 4 = 3 + 1, -4 = -3 - 1
    let col = pool.divide_polynomial(three, q, Rounding::MinRemainder);
    assert_eq!(
        got(pool, col),
        "add(mul(y, Z(_3(num))), Z(negLit(_1(num))))"
    );
    let (a, b) = (side(pool, f[2], 0), side(pool, f[2], 1));
    let r = pool.reduce_monomials(a, b);
    assert_eq!(got(pool, r), "mul(y, Z(_3(num)))");
}

#[test]
fn quotients_of_polynomial_division() {
    let mut th = int_probe(
        "",
        "probe { 0 }",
        "\\schemaVar b: Formula; \\find(b) \\replacewith(b)",
        "probe",
        "==> eq(add(Z(_1(num)), mul(mul(x, x), Z(_2(num)))), add(Z(_5(num)), x)),
             eq(mul(mul(x, y), Z(_2(num))), z)",
    );
    let f: Vec<TermIdx> = th.problem.clone().unwrap().succedent().to_vec();
    let names = th.names();
    let pool = &mut th.pool;
    let side = |p: &TermPool, f: TermIdx, i: usize| p.subs_of(f)[i];
    let (num, denom) = (side(pool, f[0], 0), side(pool, f[0], 1));
    let x = side(pool, denom, 1);
    let (l, z) = (side(pool, f[1], 0), side(pool, f[1], 1));
    let show =
        |pool: &TermPool, t: Option<TermIdx>| t.map(|t| pool.show_term(names, t).to_string());
    // the leading monomials: x * x * 2 by x
    let q = pool.poly_div_coeff(num, denom, &[], None);
    assert_eq!(show(pool, q).as_deref(), Some("mul(x, Z(_2(num)))"));
    // z is no multiple of x, but modulo x * y * 2 = z
    assert_eq!(pool.poly_div_coeff(z, x, &[], None), None);
    let q = pool.poly_div_coeff(z, x, &[(l, z)], None);
    assert_eq!(show(pool, q).as_deref(), Some("mul(y, Z(_2(num)))"));
    // not with the term to avoid in it
    let y = side(pool, side(pool, l, 0), 1);
    assert_eq!(pool.poly_div_coeff(z, x, &[(l, z)], Some(y)), None);
}

/// The instances of `probeRule`, which has no `\find` and only the free variable `t`, in `seq`.
fn loop_instances(clauses: &str, seq: &str) -> Vec<String> {
    let th = int_probe(
        "",
        &format!("probe(t: Term<int>) {{ {clauses} if eq(t, t) {{ 7 }} else {{ 0 }} }}"),
        "\\schemaVar t: int; \\add(eq(t, t) ==>)",
        "probe(t)",
        seq,
    );
    instances_of(th, "probeRule")
}

/// The instances of the rule `name`, which has no `\find` and one free variable, in the problem,
/// as `"<term> = <cost>"` in the order found.
fn instances_of(mut th: Theory, name: &str) -> Vec<String> {
    let model = CompiledCosts::new(&th);
    assert!(model.diags().is_empty(), "{:?}", model.diags());
    let id = th.rule_named(name).unwrap();
    let seq = th.problem.clone().unwrap();
    let rule = &th.rules[id as usize];
    let b = Bindings::new(rule);
    let hist = History::default();
    let mut out = Vec::new();
    model.instances(
        &mut th.pool,
        &mut InstCache::default(),
        &InstCtx {
            rule_id: id,
            rule,
            seq: &seq,
            find: None,
            bindings: &b,
            hist: &hist,
        },
        &mut out,
    );
    out.iter()
        .map(|i| {
            let t = th.pool.show_term(th.names(), i.terms[0].1).to_string();
            format!("{t} = {}", i.cost.0)
        })
        .collect()
}

#[test]
fn instantiation_loops() {
    let seq = "leq(mul(x, y), z), p(x), leq(y, x) ==> leq(z, z)";
    let spine = "instantiate t = a { for f in antec_formulas(), a in left_spine(sub(f, 0), mul) ";
    // every choice, outer loop first, equal terms once
    assert_eq!(
        loop_instances(&format!("{spine} }}"), seq),
        ["x = 7", "y = 7"]
    );
    assert_eq!(
        loop_instances(
            &format!("{spine} if has_op(f, leq) && !has_op(a, x) }}"),
            seq
        ),
        ["y = 7"]
    );
    // alternatives; `sub(f, 1)` is not defined for `p(x)`
    assert_eq!(
        loop_instances(
            &format!(
                "{spine} if !has_op(a, x) }} instantiate t = sub(f, 1) {{ for f in sequent_formulas() }}"
            ),
            seq
        ),
        ["y = 7", "z = 7", "x = 7"]
    );
    // nothing to choose from
    assert!(loop_instances("instantiate t = f { for f in succ_formulas() }", "==>").is_empty());
    // a formula is no integer term
    assert!(loop_instances("instantiate t = f { for f in antec_formulas() }", seq).is_empty());
}

/// [`TermPool::root_solutions`] against trying all small numbers.
#[test]
fn solutions_of_powers() {
    use dale_logic::arith_shape::Roots;
    let th = int_probe(
        "",
        "probe { 0 }",
        "\\schemaVar b: Formula; \\find(b) \\replacewith(b)",
        "probe",
        "==> eq(x, x), leq(x, x), geq(x, x)",
    );
    let fs: Vec<TermIdx> = th.problem.clone().unwrap().succedent().to_vec();
    let mut pool = th.pool;
    let ops: Vec<_> = fs.iter().map(|&f| pool.op_of(f)).collect();
    let [eq, leq, geq] = [0, 1, 2].map(|i| pool[ops[i]].decl());
    let x = pool.subs_of(fs[0])[0];
    for n in 2..=5u32 {
        let m = dale_logic::numeral::Monomial {
            parts: vec![x; n as usize],
            coeff: 1.into(),
        };
        let power = pool.mk_monomial(&m).unwrap();
        for l in -40i64..=40 {
            let lit = pool.mk_literal(&l.into()).unwrap();
            for (k, &op) in ops.iter().enumerate() {
                let f = pool.mk(op, &[power, lit]).unwrap();
                let holds = |v: i64| match k {
                    0 => v.pow(n) == l,
                    1 => v.pow(n) <= l,
                    _ => v.pow(n) >= l,
                };
                let range = || -50i64..=50;
                let Some((y, roots)) = pool.root_solutions(f, eq, leq, Some(geq)) else {
                    // no number or every number
                    assert!(range().all(|v| holds(v) == holds(0)), "x^{n} {k} {l}");
                    continue;
                };
                assert_eq!(y, x);
                for v in range() {
                    let b = pool.mk_literal(&v.into()).unwrap();
                    let b = pool.literal_value(b).unwrap();
                    let found = match &roots {
                        Roots::Eq(r) => b == *r,
                        Roots::Leq(r) => b <= *r,
                        Roots::Geq(r) => b >= *r,
                        Roots::Within(r) => -r <= b && b <= *r,
                        Roots::Outside(r) => b <= -r || b >= *r,
                        Roots::PlusMinus(r) => b == *r || b == -r,
                    };
                    assert_eq!(found, holds(v), "x^{n} {k} {l} at {v}: {roots:?}");
                }
            }
        }
    }
}

/// What `Int` proposes for `cut`, `sign_case_distinction` and `add_non_neg_square`.
#[test]
fn case_distinctions_of_int() {
    let instances = |mode: &str, rule: &str, seq: &str| {
        let seq = format!("\\settings {{ mode = {mode}; }} {seq}");
        let th = int_probe(
            "",
            "probe { 0 }",
            "\\schemaVar b: Formula; \\find(b) \\replacewith(b)",
            "probe",
            &seq,
        );
        instances_of(th, rule)
    };
    let square = |rel: &str, l: &str| format!("{rel}(mul(x, x), Z({l}(num))) ==>");
    for (seq, cuts) in [
        (
            square("leq", "_8"),
            &["and(geq(x, Z(negLit(_2(num)))), leq(x, Z(_2(num)))) = 1020"][..],
        ),
        (
            square("geq", "_8"),
            &["or(leq(x, Z(negLit(_3(num)))), geq(x, Z(_3(num)))) = 1050"],
        ),
        (
            square("eq", "_4"),
            &[
                "or(or(leq(x, Z(negLit(_3(num)))), geq(x, Z(_3(num)))), and(geq(x, Z(negLit(_1(num)))), leq(x, Z(_1(num))))) = 1050",
            ],
        ),
        (square("leq", "_0"), &["eq(x, Z(_0(num))) = 1000"]),
        // no solutions, or no restriction
        (square("eq", "_7"), &[]),
        (square("geq", "_0"), &[]),
        // not the power of one atom
        ("leq(mul(x, y), Z(_8(num))) ==>".into(), &[]),
        // a bound made strict, but not while there is an equation to prove
        (
            "geq(x, Z(_2(num))), leq(y, z) ==>".into(),
            &["eq(x, Z(_2(num))) = 1300"],
        ),
        ("geq(x, Z(_2(num))) ==> eq(y, z)".into(), &[]),
    ] {
        assert_eq!(instances("modelSearch", "cut", &seq), cuts, "{seq}");
        for mode in ["basic", "defOps"] {
            assert!(instances(mode, "cut", &seq).is_empty(), "{mode}: {seq}");
        }
    }

    let signs = "geq(mul(x, y), Z(_1(num))), leq(z, Z(_3(num)))";
    for (seq, expected) in [
        (
            format!("{signs} ==>"),
            &["x = 1200", "y = 1200", "z = 1200"][..],
        ),
        // known signs
        (
            format!("{signs}, geq(x, Z(_1(num))), leq(y, Z(negLit(_1(num)))) ==>"),
            &["z = 1200"],
        ),
        (
            format!("{signs}, eq(z, x), geq(x, Z(_0(num))) ==>"),
            &["x = 1200", "y = 1200"],
        ),
        (format!("{signs} ==> eq(x, y)"), &[]),
    ] {
        let rule = "sign_case_distinction";
        assert_eq!(instances("modelSearch", rule, &seq), expected, "{seq}");
        assert!(instances("defOps", rule, &seq).is_empty(), "{seq}");
    }

    let seq = "leq(mul(mul(x, y), y), z) ==> eq(mul(mul(z, z), Z(_3(num))), x), p(mul(x, x))";
    for mode in ["basic", "modelSearch"] {
        assert_eq!(
            instances(mode, "add_non_neg_square", seq),
            ["y = -1400", "z = -1400"]
        );
    }
}
