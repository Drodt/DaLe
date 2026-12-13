//! Proofs with the rules of `std::Prop`, loaded through `dale-theory`, of problems given
//! as `\problem`s, searched by the best-first strategy.

mod common;

use common::*;
use dale_logic::NodeId;
use dale_strategy::*;

fn search(seq: &str, cfg: &Config) -> Outcome {
    let (mut th, s) = prop_goal(seq);
    let costs = RulesetCosts::from_table(&th, &TABLE);
    prove_theory(&mut th, &costs, s, cfg)
}

fn proves(seq: &str, max_steps: usize) -> Outcome {
    search(
        seq,
        &Config {
            max_steps,
            ..Config::default()
        },
    )
}

#[test]
fn simple_tautologies_close() {
    for f in [
        "imp(p0, p0)",
        "or(p0, not(p0))",
        "imp(and(p0, p1), or(p1, p2))",
        "equiv(and(p0, p1), and(p1, p0))",
        "imp(imp(imp(p0, p1), p0), p0)",
        "equiv(not(or(p0, p1)), and(not(p0), not(p1)))",
        "or(true, p3)",
    ] {
        let out = proves(&format!("==> {f}"), 10_000);
        assert!(out.closed, "{f}: {} open goals", out.open());
        assert!(out.stuck.is_empty());
    }
}

#[test]
fn non_tautologies_stay_open() {
    for f in [
        "p0",
        "imp(p0, p1)",
        "or(p0, p1)",
        "equiv(p0, not(p0))",
        "false",
    ] {
        let out = proves(&format!("==> {f}"), 10_000);
        assert!(!out.closed, "{f} closed");
        assert!(!out.stuck.is_empty() && !out.out_of_steps);
        assert_eq!(out.open(), out.stuck.len());
    }
}

/// `all_unused` / `ex_unused` (with `\notFreeIn`) remove vacuous quantifiers, and only those.
#[test]
fn vacuous_quantifiers_are_removed() {
    let mut table = TABLE.to_vec();
    table.push(("elim_quantifier", Cost(-11000)));
    let run = |seq: &str| {
        let (mut th, s) = prop_goal(&format!("\\use std::FOL::*; {seq}"));
        let costs = RulesetCosts::from_table(&th, &table);
        let out = prove_theory(&mut th, &costs, s, &Config::default());
        let stuck: Vec<String> = out
            .stuck
            .iter()
            .map(|&g| {
                th.pool
                    .show_sequent(th.names(), out.tree.sequent(g))
                    .to_string()
            })
            .collect();
        (out.closed, stuck)
    };
    assert!(run("==> exists<Any>(all<Any>(imp(p0, p0)))").0);
    assert!(run("all<Any>(and(p0, not(p0))) ==>").0);
    // a quantifier whose variable is used stays (no other FOL rule is automatic here)
    let (closed, stuck) = run("==> all<Any>(all<Any>(subst<Any, Formula>(var(1), p0)))");
    assert!(!closed);
    assert_eq!(
        stuck,
        [" ==> all<Any>(subst<Any, Formula>(var<Any>[0], p0))"]
    );
}

/// Skolemization yields the instance directly (the substitution of `allRight` is evaluated), so
/// first-order goals that need no instantiation close; `apply_subst` evaluates substitutions of
/// the problem.
#[test]
fn skolemized_goals_close() {
    let mut table = TABLE.to_vec();
    table.push(("delta", Cost(-6000)));
    table.push(("try_apply_subst", Cost(-10000)));
    let run = |seq: &str| {
        let extra = "\\predicates { q(Any); }";
        let mut th = prop_problem_with(extra, &format!("\\use std::FOL::*; {seq}"));
        let s = th.problem.clone().unwrap();
        let costs = RulesetCosts::from_table(&th, &table);
        prove_theory(&mut th, &costs, s, &Config::default())
    };
    for f in [
        "==> all<Any>(or(q(var(0)), not(q(var(0)))))",
        "exists<Any>(and(q(var(0)), not(q(var(0))))) ==>",
        "==> all<Any>(all<Any>(imp(q(var(1)), q(var(1)))))",
        // a substitution in the problem
        "==> all<Any>(subst<Any, Formula>(var(0), imp(q(var(0)), q(var(0)))))",
    ] {
        let out = run(f);
        assert!(out.closed, "{f}: {} open goals", out.open());
    }
    // a goal that needs an instance stays open (`gamma` is not automatic)
    assert!(!run("all<Any>(q(var(0))) ==> exists<Any>(q(var(0)))").closed);
}

#[test]
fn sequent_problems() {
    assert!(proves("p0, imp(p0, p1) ==> p1", 1_000).closed);
    assert!(proves("false ==>", 1_000).closed);
    assert!(!proves("p0 ==> p1", 1_000).closed);
}

/// The cheapest candidate is applied: `close` before any decomposition.
#[test]
fn cheapest_first() {
    let out = proves("p0, and(p1, p2) ==> or(p2, p3), p0", 100);
    assert!(out.closed);
    assert_eq!(out.steps, 1);
}

/// Rules in no ruleset of the table are never applied.
#[test]
fn only_automatic_rules() {
    let (mut th, s) = prop_goal("==> and(p0, not(p0))");
    let costs = RulesetCosts::from_table(&th, &[("alpha", Cost(0))]);
    let out = prove_theory(&mut th, &costs, s, &Config::default());
    // `andRight` is `beta`: nothing applies
    assert_eq!(out.steps, 0);
    assert_eq!(out.stuck, [out.tree.root()]);
    // `top` costs are not automatic either
    let costs = RulesetCosts::from_table(&th, &[("beta", Cost::TOP)]);
    assert_eq!(costs.rule_cost(th.rule_named("andRight").unwrap()), None);
}

#[test]
fn stop_on_failure_and_step_limit() {
    // two branches; the first (`p0`) is stuck
    let cfg = Config {
        stop_on_failure: true,
        ..Config::default()
    };
    let out = search("==> and(p0, imp(and(p1, p2), p1))", &cfg);
    assert!(!out.closed && out.stuck.len() == 1 && out.open() == 2);
    let out = search("==> and(p0, imp(and(p1, p2), p1))", &Config::default());
    assert!(out.stuck.len() == 1 && out.open() == 1);
    let out = proves("==> imp(imp(imp(p0, p1), p0), p0)", 2);
    assert!(out.out_of_steps && out.steps == 2 && !out.closed);
}

/// The verdict of the prover equals the truth table on random formulas, with and without the
/// age term, and with branching preferred over decomposition.
#[test]
fn random_formulas_agree_with_truth_tables() {
    let beta_first = [
        ("closure", Cost(-15000)),
        ("concrete", Cost(-11000)),
        ("alpha", Cost(0)),
        ("beta", Cost(-7000)),
    ];
    let mut r = Rng(0x9E37_79B9_7F4A_7C15);
    let (mut taut, mut non) = (0, 0);
    for _ in 0..200 {
        let f = random_formula(&mut r, 4);
        // one theory for the three searches, rolled back after each
        let (mut th, s) = prop_goal(&format!("==> {}", f.text()));
        for (age_weight, table) in [(1, &TABLE), (0, &TABLE), (1, &beta_first)] {
            let costs = RulesetCosts::from_table(&th, table);
            let cfg = Config {
                age_weight,
                ..Config::default()
            };
            let cp = th.pool.checkpoint();
            let out = prove_theory(&mut th, &costs, s.clone(), &cfg);
            th.pool.rollback(cp).unwrap();
            assert!(!out.out_of_steps, "did not terminate: {}", f.text());
            assert_eq!(out.closed, f.is_tautology(), "{} ({table:?})", f.text());
        }
        if f.is_tautology() {
            taut += 1
        } else {
            non += 1
        }
    }
    // the corpus has both kinds
    assert!(taut > 10 && non > 10, "{taut} tautologies, {non} others");
}

#[test]
fn example_problem_file() {
    let mut th = dale_theory::Theory::load(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../dale-syn/examples/PropProblem.dale"
    ))
    .unwrap_or_else(|e| panic!("{e}"));
    let seq = th.problem.clone().unwrap();
    let costs = RulesetCosts::from_table(&th, &TABLE);
    assert!(prove_theory(&mut th, &costs, seq, &Config::default()).closed);
}

/// The theory's own costs ([`CompiledCosts`]): with `beta` at `top`, as `std::Prop` says,
/// only proofs without branching close; `replace_known_left` makes this one of them
/// (`imp(p0, p1)` becomes `imp(true, p1)`, then `p1`).
#[test]
fn the_theory_costs_prove_without_branching() {
    let (mut th, s) = prop_goal("p0, imp(p0, p1) ==> p1");
    let costs = CompiledCosts::new(&th);
    assert!(costs.diags().is_empty());
    let cfg = Config {
        check_agendas: true,
        ..Config::default()
    };
    let out = prove_theory(&mut th, &costs, s, &cfg);
    assert!(out.closed);
    let used: Vec<&str> = (0..out.tree.num_nodes())
        .filter_map(|i| out.tree.step_of(NodeId::from_u32(i as u32)))
        .map(|st| th.name(th.info[st.application().rule as usize].name))
        .collect();
    assert!(used.contains(&"replace_known_left"), "{used:?}");
    // a branching proof does not close
    let (mut th, s) = prop_goal("==> and(p0, imp(p0, p0))");
    let costs = CompiledCosts::new(&th);
    assert!(!prove_theory(&mut th, &costs, s, &cfg).closed);
}

/// The theory's own costs with `beta` made automatic (`override beta { 0 }`): the verdict equals
/// the truth table, and the agendas agree with the candidates computed from scratch.
#[test]
fn compiled_costs_agree_with_truth_tables() {
    let mut r = Rng(0x2545_F491_4F6C_DD1D);
    let (mut taut, mut non) = (0, 0);
    for i in 0..150 {
        let f = random_formula(&mut r, 4);
        let mut th = prop_problem_with(
            "\\rulesets { override beta { 0 } }",
            &format!("==> {}", f.text()),
        );
        let s = th.problem.clone().unwrap();
        let costs = CompiledCosts::new(&th);
        let cfg = Config {
            check_agendas: i % 3 == 0,
            ..Config::default()
        };
        let out = prove_theory(&mut th, &costs, s, &cfg);
        assert!(!out.out_of_steps, "did not terminate: {}", f.text());
        assert_eq!(out.closed, f.is_tautology(), "{}", f.text());
        if out.closed { taut += 1 } else { non += 1 }
    }
    assert!(taut > 10 && non > 10, "{taut} tautologies, {non} others");
}

/// A rule that adds a formula and keeps its find, so its candidate stays: with `no_duplicate_app`
/// it is applied once per find. Without the guard too: a rule that keeps its find formula gets it
/// anyway (as KeY's `NonDuplicateAppFeature` on every rule).
#[test]
fn no_duplicate_app_stops_repetition() {
    let rule = |guard: &str| {
        format!(
            "\\rulesets {{ again {{ {guard} -20000 }} }}
             \\rules {{ again {{ \\schemaVar b: Formula; \\find(==> b) \\add(b ==>) \\rulesets(again) }} }}"
        )
    };
    let cfg = Config {
        max_steps: 200,
        ..Config::default()
    };
    let run = |guard: &str, threads: usize| {
        let mut th = prop_problem_with(&rule(guard), "==> p0, p1");
        let s = th.problem.clone().unwrap();
        let costs = CompiledCosts::new(&th);
        assert!(costs.diags().is_empty(), "{:?}", costs.diags());
        let again = th.rule_named("again").unwrap();
        let out = prove_theory(
            &mut th,
            &costs,
            s,
            &Config {
                threads,
                ..cfg.clone()
            },
        );
        let n = (0..out.tree.num_steps())
            .filter(|&i| {
                out.tree
                    .step(dale_logic::StepId::from_usize(i))
                    .application()
                    .rule
                    == again
            })
            .count();
        (out, n)
    };
    for guard in ["guard no_duplicate_app;", ""] {
        for threads in [1, 4] {
            let (out, n) = run(guard, threads);
            // `again` is cheaper than `close`: it is applied to `p0` and `p1` once each, then
            // `close` closes the goal
            assert!(
                out.closed && !out.out_of_steps,
                "`{guard}`, {threads} threads"
            );
            assert_eq!(n, 2);
        }
    }
}

/// `cut_direct` with quantifiers, as in KeY: never on a formula that mentions the quantified
/// variable (the matcher rejects it: the cut formula is added outside the quantifier), but on a
/// closed atom inside a quantified clause set.
#[test]
fn cut_direct_below_quantifiers() {
    let extra = "\\predicates { q(Any); r(Any); w; } \\functions { c -> Any; d -> Any; }";
    let cuts = |seq: &str, threads: usize| {
        let mut th = prop_problem_with(extra, &format!("\\use std::FOL::*; {seq}"));
        let s = th.problem.clone().unwrap();
        let costs = CompiledCosts::new(&th);
        assert!(costs.diags().is_empty(), "{:?}", costs.diags());
        let cut = th.rule_named("cut_direct").unwrap();
        let cfg = Config {
            max_steps: 100,
            check_agendas: true,
            threads,
            ..Config::default()
        };
        let out = prove_theory(&mut th, &costs, s, &cfg);
        (0..out.tree.num_steps())
            .map(|i| {
                out.tree
                    .step(dale_logic::StepId::from_usize(i))
                    .application()
            })
            .filter(|a| a.rule == cut)
            .map(|a| {
                let f = a.inst.svs[0].unwrap();
                th.pool.show_term(th.names(), f).to_string()
            })
            .collect::<Vec<_>>()
    };
    for threads in [1, 3] {
        // panicked before: `cut_direct` on `q(var(0))`
        assert!(cuts("all<Any>(q(var(0))), r(d) ==> q(c)", threads).is_empty());
        assert_eq!(cuts("all<Any>(or(q(var(0)), w)) ==> r(c)", threads), ["w"]);
    }
}
