//! The incremental agendas (step 3) hold exactly the candidates computed from scratch (step 2),
//! on every goal, and so the prover finds the same proof with and without them.

mod common;

use common::*;
use dale_logic::{PosInOccurrence, RuleId, StepId};
use dale_strategy::*;
use dale_theory::Theory;

/// Also the `replace_known_*` rules: term finds with an `\assumes` that the find fixes.
const WITH_KNOWN: [(&str, Cost); 6] = [
    ("closure", Cost(-15000)),
    ("concrete", Cost(-11000)),
    ("replace_known_left", Cost(-5000)),
    ("replace_known_right", Cost(-5000)),
    ("alpha", Cost(-7000)),
    ("beta", Cost(0)),
];

/// Rules whose `\assumes` the find does not fix (two patterns on one side), a find with parts
/// on both sides, and a rule without find.
const EXTRA_RULES: &str = r"
  \rules {
    mpClose {
      \schemaVar b: Formula;
      \schemaVar c: Formula;
      \assumes(imp(b, c), b ==>)
      \find(==> c)
      \closegoal
      \rulesets(closure)
    }
    closeBoth {
      \schemaVar b: Formula;
      \find(b ==> b)
      \closegoal
      \rulesets(closure)
    }
    contradiction {
      \schemaVar b: Formula;
      \assumes(b, not(b) ==>)
      \closegoal
      \rulesets(closure)
    }
    orKnown {
      \schemaVar b: Formula;
      \schemaVar c: Formula;
      \assumes(or(b, c) ==> c)
      \find(not(b))
      \replacewith(false)
      \rulesets(concrete)
    }
  }
";

/// What the proof did: per step, the node, rule and positions; and the number of nodes.
type Trace = (
    Vec<(usize, RuleId, Vec<PosInOccurrence>, Vec<PosInOccurrence>)>,
    usize,
);

fn trace(out: &Outcome) -> Trace {
    let t = &out.tree;
    let steps = (0..t.num_steps())
        .map(|i| {
            let s = t.step(StepId::from_usize(i));
            let a = s.application();
            (
                s.node().index(),
                a.rule,
                a.find.to_vec(),
                a.assumes.to_vec(),
            )
        })
        .collect();
    (steps, t.num_nodes())
}

/// Proves `seq` (with the declarations `extra`) from scratch and with checked incremental
/// agendas, under the costs that `costs` makes for the theory, and compares the proofs. Both
/// proofs are searched in one loaded theory, whose pool is rolled back in between.
fn same_proof_with<C: CostModel + Sync>(
    extra: &str,
    seq: &str,
    costs: impl FnOnce(&Theory) -> C,
    age_weight: i64,
) -> Outcome {
    let mut th = prop_problem_with(extra, seq);
    let s = th.problem.clone().unwrap();
    let costs = costs(&th);
    let base = Config {
        max_steps: 3_000,
        age_weight,
        ..Config::default()
    };
    let cp = th.pool.checkpoint();
    let scratch = prove_theory(
        &mut th,
        &costs,
        s.clone(),
        &Config {
            incremental: false,
            ..base.clone()
        },
    );
    th.pool.rollback(cp).unwrap();
    let inc = prove_theory(
        &mut th,
        &costs,
        s,
        &Config {
            check_agendas: true,
            ..base
        },
    );
    assert_eq!(trace(&inc), trace(&scratch), "{seq}");
    assert_eq!(inc.closed, scratch.closed);
    assert_eq!(inc.stuck, scratch.stuck);
    inc
}

/// [`same_proof_with`] the costs of a table.
fn same_proof(extra: &str, seq: &str, table: &[(&str, Cost)], age_weight: i64) -> Outcome {
    same_proof_with(
        extra,
        seq,
        |th| RulesetCosts::from_table(th, table),
        age_weight,
    )
}

fn random_sequent(r: &mut Rng) -> String {
    let side = |r: &mut Rng| {
        (0..r.below(3) + 1)
            .map(|_| random_formula(r, 3).text())
            .collect::<Vec<_>>()
            .join(", ")
    };
    let a = side(r);
    let s = side(r);
    format!("{a} ==> {s}")
}

#[test]
fn random_sequents() {
    for (extra, table, age) in [
        ("", &TABLE[..], 1),
        ("", &TABLE[..], 0),
        ("", &WITH_KNOWN[..], 1),
        (EXTRA_RULES, &WITH_KNOWN[..], 1),
    ] {
        let mut r = Rng(0x2545_F491_4F6C_DD1D);
        let mut closed = 0;
        for _ in 0..120 {
            let seq = random_sequent(&mut r);
            closed += same_proof(extra, &seq, table, age).closed as u32;
        }
        assert!(closed > 10 && closed < 110, "{closed} of 120 closed");
    }
}

/// The extra rules are used: each is the first rule applied in one of these goals.
#[test]
fn extra_rules_apply() {
    let th = prop_problem_with(EXTRA_RULES, "==> p0");
    for (seq, rule) in [
        ("imp(p0, p1), p0 ==> p1", "mpClose"),
        ("p2, imp(p0, p1), p0 ==> p1", "mpClose"),
        ("p0, not(p0) ==> p3", "contradiction"),
        ("or(p0, p1) ==> p1, not(p0)", "orKnown"),
    ] {
        let out = same_proof(EXTRA_RULES, seq, &WITH_KNOWN, 1);
        let first = out.tree.step(StepId::from_usize(0)).application().rule;
        assert_eq!(first, th.rule_named(rule).unwrap(), "{seq}");
    }
    // `closeBoth` and `close` both close this; which one is the tie-break's business
    assert!(same_proof(EXTRA_RULES, "p0, p1 ==> p1", &WITH_KNOWN, 1).closed);
}

/// Nested conjunctions decomposed in place, between other formulas, use up the room between
/// labels (each step puts two new formulas where one was); the agenda is then built anew, and
/// still agrees.
#[test]
fn labels_run_out() {
    let mut f = "p1".to_string();
    let mut q = "p2".to_string();
    for _ in 0..60 {
        q = format!("or(p2, {q})");
        f = format!("and({f}, {q})");
    }
    let out = same_proof("", &format!("p0, {f}, p2 ==> p3"), &TABLE, 1);
    assert!(!out.closed && out.steps >= 60);
    let out = same_proof("", &format!("p0, {f}, p2 ==> p1"), &TABLE, 1);
    assert!(out.closed);
}

/// The agendas with the theory's own costs ([`CompiledCosts`], `beta` made automatic), whose
/// `replace_known_*` candidates depend on the match: the same proofs as from scratch.
#[test]
fn random_sequents_compiled_costs() {
    let extra = "\\rulesets { override beta { 0 } }";
    let mut r = Rng(0x9E37_79B9_7F4A_7C15);
    let mut closed = 0;
    for _ in 0..120 {
        let seq = random_sequent(&mut r);
        closed += same_proof_with(extra, &seq, CompiledCosts::new, 1).closed as u32;
    }
    assert!(closed > 10 && closed < 110, "{closed} of 120 closed");
}

/// Costs that read the rest of the sequent or the history ([`VOLATILE`], computed again on every
/// goal): the agendas give the same proofs as from scratch.
#[test]
fn random_sequents_volatile_costs() {
    for extra in VOLATILE {
        let th = prop_problem_with(extra, "==> p0");
        let m = CompiledCosts::new(&th);
        assert!(m.diags().is_empty(), "{:?}", m.diags());
        let volatile = (0..th.rules.len() as RuleId)
            .filter(|&r| m.is_volatile(r))
            .count();
        assert!(volatile > 0, "{extra}");
        let mut r = Rng(0x0F0F_1E1E_2D2D_3C3C);
        let mut closed = 0;
        for _ in 0..120 {
            let seq = random_sequent(&mut r);
            closed += same_proof_with(extra, &seq, CompiledCosts::new, 1).closed as u32;
        }
        assert!(
            closed > 10 && closed < 110,
            "{extra}: {closed} of 120 closed"
        );
    }
}
