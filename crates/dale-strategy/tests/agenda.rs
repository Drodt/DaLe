//! The incremental agendas (step 3) hold exactly the candidates computed from scratch (step 2),
//! on every goal, and so the prover finds the same proof with and without them.

mod common;

use common::*;
use dale_logic::{PosInOccurrence, RuleId, StepId};
use dale_strategy::*;

const TABLE: [(&str, Cost); 4] = [
    ("closure", Cost(-15000)),
    ("concrete", Cost(-11000)),
    ("alpha", Cost(-7000)),
    ("beta", Cost(0)),
];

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

fn run(extra: &str, seq: &str, table: &[(&str, Cost)], cfg: &Config) -> Outcome {
    let mut th = prop_problem_with(extra, seq);
    let s = th.problem.clone().unwrap();
    let costs = RulesetCosts::from_table(&th, table);
    prove_theory(&mut th, &costs, s, cfg)
}

/// Proves `seq` with checked incremental agendas and from scratch, and compares the proofs.
fn same_proof(extra: &str, seq: &str, table: &[(&str, Cost)], age_weight: i64) -> Outcome {
    let base = Config {
        max_steps: 3_000,
        age_weight,
        ..Config::default()
    };
    let inc = run(
        extra,
        seq,
        table,
        &Config {
            check_agendas: true,
            ..base.clone()
        },
    );
    let scratch = run(
        extra,
        seq,
        table,
        &Config {
            incremental: false,
            ..base
        },
    );
    assert_eq!(trace(&inc), trace(&scratch), "{seq}");
    assert_eq!(inc.closed, scratch.closed);
    assert_eq!(inc.stuck, scratch.stuck);
    inc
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
    let go = |seq: &str, cfg: &Config| {
        let mut th = prop_problem_with(extra, seq);
        let s = th.problem.clone().unwrap();
        let costs = CompiledCosts::new(&th);
        prove_theory(&mut th, &costs, s, cfg)
    };
    let mut r = Rng(0x9E37_79B9_7F4A_7C15);
    let mut closed = 0;
    for _ in 0..120 {
        let seq = random_sequent(&mut r);
        let base = Config {
            max_steps: 3_000,
            ..Config::default()
        };
        let inc = go(
            &seq,
            &Config {
                check_agendas: true,
                ..base.clone()
            },
        );
        let scratch = go(
            &seq,
            &Config {
                incremental: false,
                ..base
            },
        );
        assert_eq!(trace(&inc), trace(&scratch), "{seq}");
        closed += inc.closed as u32;
    }
    assert!(closed > 10 && closed < 110, "{closed} of 120 closed");
}
