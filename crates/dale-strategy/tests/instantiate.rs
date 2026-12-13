//! The instantiation phase ([`CostModel::instances`]): `allLeft` and `exRight` of `std::FOL`,
//! whose `t` no pattern binds, instantiated by a test model with the closed terms of the goal.

mod common;

use common::*;
use dale_logic::{Bindings, NodeId, RuleId, SubtermWalk, TermIdx, TermPool};
use dale_strategy::*;
use dale_theory::Theory;

/// [`RulesetCosts`] from [`TABLE`] (with `delta`), plus `gamma`: its rules are instantiated with
/// every closed subterm of the goal's formulas, in the order of the sequent, each at `cost`, but
/// not with an instance the branch already applied.
struct Instantiating {
    base: RulesetCosts,
    gamma: Vec<RuleId>,
    cost: Cost,
}

impl Instantiating {
    fn new(th: &Theory, cost: Cost) -> Self {
        let mut table = TABLE.to_vec();
        table.push(("delta", Cost(-6000)));
        let gamma = ["allLeft", "exRight"]
            .iter()
            .map(|n| th.rule_named(n).unwrap())
            .collect();
        Instantiating {
            base: RulesetCosts::from_table(th, &table),
            gamma,
            cost,
        }
    }
}

impl CostModel for Instantiating {
    fn is_automatic(&self, rule: RuleId) -> bool {
        self.gamma.contains(&rule) || self.base.is_automatic(rule)
    }

    fn cost(&self, cx: &CostCtx<'_>) -> Cost {
        if self.gamma.contains(&cx.rule_id) {
            Cost::ZERO
        } else {
            self.base.cost(cx)
        }
    }

    fn needs_history(&self) -> bool {
        true
    }

    fn instantiates(&self, rule: RuleId) -> bool {
        self.gamma.contains(&rule)
    }

    fn instances(
        &self,
        pool: &mut TermPool,
        _cache: &mut InstCache,
        cx: &InstCtx<'_>,
        out: &mut Vec<Instance>,
    ) {
        let t = cx.rule.free_svs()[0];
        let mut seen: Vec<TermIdx> = Vec::new();
        let mut walk = SubtermWalk::default();
        for &f in cx.seq.antecedent().iter().chain(cx.seq.succedent().iter()) {
            walk.walk(pool, f, |s, _| {
                if pool[s].loose() == 0 && !seen.contains(&s) {
                    seen.push(s);
                }
                true
            });
        }
        for s in seen {
            let mut b: Bindings = cx.bindings.clone();
            // terms of another sort are dropped by the strategy; here they are skipped to look
            // into the history
            if b.set(pool, cx.rule, t, s).is_err() || cx.hist.applied(cx.rule_id, &b, None) {
                continue;
            }
            out.push(Instance {
                terms: vec![(t, s)],
                cost: self.cost,
            });
        }
    }
}

const DECLS: &str = "\\predicates { q(Any); r(Any); } \\functions { c -> Any; d -> Any; f(Any) -> Any; g(Any, Any) -> Any; }";

fn load(seq: &str) -> Theory {
    prop_problem_with(DECLS, &format!("\\use std::FOL::*; {seq}"))
}

fn run(seq: &str, cfg: &Config) -> (Theory, Outcome) {
    let mut th = load(seq);
    let s = th.problem.clone().unwrap();
    let costs = Instantiating::new(&th, Cost(1000));
    let out = prove_theory(&mut th, &costs, s, cfg);
    (th, out)
}

fn cfg() -> Config {
    Config {
        max_steps: 2000,
        stop_on_failure: true,
        ..Config::default()
    }
}

/// The instances the proof applied, in the order of the steps: rule name and term.
fn instances(th: &Theory, out: &Outcome) -> Vec<(String, String)> {
    let gamma = Instantiating::new(th, Cost::ZERO).gamma;
    (0..out.tree.num_steps())
        .map(|i| {
            out.tree
                .step(dale_logic::StepId::from_usize(i))
                .application()
        })
        .filter(|app| gamma.contains(&app.rule))
        .map(|app| {
            let r = &th.rules[app.rule as usize];
            let t = app.inst.svs[r.free_svs()[0].0 as usize].unwrap();
            (
                th.name(th.info[app.rule as usize].name).to_string(),
                th.pool.show_term(th.names(), t).to_string(),
            )
        })
        .collect()
}

#[test]
fn goals_that_need_an_instance_close() {
    for seq in [
        "all<Any>(q(var(0))) ==> q(c)",
        "q(c) ==> exists<Any>(q(var(0)))",
        "all<Any>(q(var(0))), r(c) ==> exists<Any>(q(var(0)))",
        "all<Any>(imp(q(var(0)), r(f(var(0))))), q(c) ==> r(f(c))",
        // two steps of a chain: the instance `f(c)` only exists once `c` is used
        "all<Any>(imp(q(var(0)), q(f(var(0))))), q(c) ==> q(f(f(c)))",
    ] {
        for incremental in [true, false] {
            let (th, out) = run(
                seq,
                &Config {
                    incremental,
                    check_agendas: incremental,
                    ..cfg()
                },
            );
            assert!(
                out.closed,
                "{seq} (incremental {incremental}): {} open, instances {:?}",
                out.open(),
                instances(&th, &out)
            );
        }
    }
}

/// The test model only offers terms of the goal: without one of sort `Any` there is no instance
/// (KeY would fall back to a fresh constant).
#[test]
fn no_term_no_instance() {
    let (th, out) = run("==> exists<Any>(or(q(var(0)), not(q(var(0)))))", &cfg());
    assert!(!out.closed && instances(&th, &out).is_empty());
}

/// Without the hook, the strategy does not consider the rules at all.
#[test]
fn rules_with_free_svs_need_the_hook() {
    struct NoHook(Instantiating);
    impl CostModel for NoHook {
        fn is_automatic(&self, rule: RuleId) -> bool {
            self.0.is_automatic(rule)
        }
        fn cost(&self, cx: &CostCtx<'_>) -> Cost {
            self.0.cost(cx)
        }
    }
    let mut th = load("all<Any>(q(var(0))) ==> q(c)");
    let s = th.problem.clone().unwrap();
    let costs = NoHook(Instantiating::new(&th, Cost(1000)));
    let out = prove_theory(&mut th, &costs, s, &cfg());
    assert!(!out.closed && out.steps == 0);
}

/// Among instances of equal cost the first one offered is applied, and an instance of cost
/// `TOP`, or one that does not fit, is never applied.
#[test]
fn order_and_filtering_of_instances() {
    // `d` comes before `c` in the sequent, so it is tried first; it does not help, and the
    // history keeps it from being tried again, so `c` comes next
    let (th, out) = run("all<Any>(q(var(0))), r(d) ==> q(c)", &cfg());
    assert!(out.closed);
    let got = instances(&th, &out);
    assert_eq!(got[0].1, "d", "{got:?}");
    assert!(got.iter().any(|(_, t)| t == "c"), "{got:?}");
    // the formulas themselves (sort `Formula`) are offered too, and dropped by `Bindings::set`
    assert!(
        got.iter().all(|(_, t)| ["c", "d"].contains(&t.as_str())),
        "{got:?}"
    );
}

/// A cheaper closed candidate wins over an instance, a dearer one loses.
#[test]
fn instances_compete_with_other_candidates() {
    let seq = "all<Any>(q(var(0))) ==> q(c), and(p0, p1)";
    let first_rule = |cost: i64| {
        let mut th = load(seq);
        let s = th.problem.clone().unwrap();
        let costs = Instantiating::new(&th, Cost(cost));
        let out = prove_theory(&mut th, &costs, s, &cfg());
        assert!(out.closed);
        let app = out
            .tree
            .step(dale_logic::StepId::from_usize(0))
            .application();
        th.name(th.info[app.rule as usize].name).to_string()
    };
    // `andRight` is `beta`, cost 0
    assert_eq!(first_rule(-1), "allLeft");
    assert_ne!(first_rule(1), "allLeft");
}

/// The proof with instances is the same incrementally, from scratch and in parallel.
#[test]
fn proofs_agree_across_modes() {
    let seq =
        "all<Any>(imp(q(var(0)), q(f(var(0))))), q(c), and(p0, p1) ==> q(f(f(c))), and(p1, p0)";
    let shape = |out: &Outcome, th: &Theory| {
        let mut v = Vec::new();
        for i in 0..out.tree.num_nodes() {
            let n = NodeId::from_usize(i);
            v.push((
                th.pool
                    .show_sequent(th.names(), out.tree.sequent(n))
                    .to_string(),
                out.tree.step_of(n).map(|s| s.application().rule),
            ));
        }
        v
    };
    let mut want = None;
    for (incremental, threads) in [(true, 1), (false, 1), (true, 4), (false, 3)] {
        let (th, out) = run(
            seq,
            &Config {
                incremental,
                threads,
                ..cfg()
            },
        );
        assert!(out.closed, "incremental {incremental}, {threads} threads");
        let got = shape(&out, &th);
        match &want {
            None => want = Some(got),
            Some(w) => assert_eq!(&got, w, "incremental {incremental}, {threads} threads"),
        }
    }
}

/// The theory's own costs for `gamma` (the others from [`TABLE`]), with `gamma` instantiated by
/// every closed term of the goal, without looking at the history: the guard `no_duplicate_app`
/// of `gamma` has to keep an instance from being applied again.
struct Compiled {
    costs: CompiledCosts,
    base: RulesetCosts,
    gamma: Vec<RuleId>,
}

impl CostModel for Compiled {
    fn is_automatic(&self, rule: RuleId) -> bool {
        if self.gamma.contains(&rule) {
            self.costs.is_automatic(rule)
        } else {
            self.base.is_automatic(rule)
        }
    }
    fn cost(&self, cx: &CostCtx<'_>) -> Cost {
        if self.gamma.contains(&cx.rule_id) {
            self.costs.cost(cx)
        } else {
            self.base.cost(cx)
        }
    }
    fn is_volatile(&self, rule: RuleId) -> bool {
        self.gamma.contains(&rule) && self.costs.is_volatile(rule)
    }
    fn needs_history(&self) -> bool {
        self.costs.needs_history()
    }
    fn instantiates(&self, rule: RuleId) -> bool {
        self.gamma.contains(&rule)
    }
    fn instances(
        &self,
        pool: &mut TermPool,
        _cache: &mut InstCache,
        cx: &InstCtx<'_>,
        out: &mut Vec<Instance>,
    ) {
        let t = cx.rule.free_svs()[0];
        let mut seen: Vec<TermIdx> = Vec::new();
        let mut walk = SubtermWalk::default();
        for &f in cx.seq.antecedent().iter().chain(cx.seq.succedent().iter()) {
            walk.walk(pool, f, |s, _| {
                if pool[s].loose() == 0 && !seen.contains(&s) {
                    seen.push(s);
                }
                true
            });
        }
        out.extend(seen.into_iter().map(|s| Instance {
            terms: vec![(t, s)],
            cost: Cost(1000),
        }));
    }
}

/// The approval: `gamma`'s guard, evaluated with the instance bound, vetoes the instances the
/// branch already applied. `allLeft` keeps its find formula, so it gets the guard even if its
/// ruleset does not say so (as KeY's `NonDuplicateAppFeature` on every rule).
#[test]
fn the_gamma_guard_vetoes_repeated_instances() {
    let run = |gamma: &str, threads: usize| {
        let extra = format!(
            "{DECLS} \\rulesets {{ override std::FOL::gamma(t: Term<Any>) {{ {gamma} }} }}"
        );
        let mut th = prop_problem_with(
            &extra,
            "\\use std::FOL::*; all<Any>(q(var(0))), r(d) ==> q(c)",
        );
        let s = th.problem.clone().unwrap();
        let gamma = ["allLeft", "exRight"]
            .iter()
            .map(|n| th.rule_named(n).unwrap())
            .collect();
        let costs = Compiled {
            costs: CompiledCosts::new(&th),
            base: RulesetCosts::from_table(&th, &TABLE),
            gamma,
        };
        let cfg = Config {
            max_steps: 200,
            threads,
            check_agendas: true,
            ..Config::default()
        };
        let out = prove_theory(&mut th, &costs, s, &cfg);
        let got = instances(&th, &out);
        (out, got)
    };
    for gamma in ["guard no_duplicate_app; 1000", "1000"] {
        for threads in [1, 4] {
            let (out, got) = run(gamma, threads);
            assert!(out.closed, "`{gamma}`, {threads} threads: {got:?}");
            let ts: Vec<&str> = got.iter().map(|(_, t)| t.as_str()).collect();
            assert_eq!(ts, ["d", "c"]);
        }
    }
}

/// The theory's own costs, `gamma` included: its instances come from its `instantiate` clause.
fn run_std(seq: &str) -> (Theory, Outcome, Vec<String>) {
    let mut th = prop_problem_with(
        DECLS,
        &format!("\\use std::FOL::*; \\use std::Eq::*; {seq}"),
    );
    let s = th.problem.clone().unwrap();
    let costs = CompiledCosts::new(&th);
    let out = prove_theory(&mut th, &costs, s, &cfg());
    let got = instances(&th, &out).into_iter().map(|(_, t)| t).collect();
    (th, out, got)
}

/// Two-sided matching: the trigger `q(g(c, y))` matches no closed term, but unifies with
/// `q(g(x, d))` of the other quantified formula, which gives `y := d` (KeY's
/// `TwoSidedMatching`; the shape of `pred_log/quantifiers.key`).
#[test]
fn std_gamma_two_sided() {
    let (_, out, got) = run_std("all<Any>(q(g(c, var(0)))), all<Any>(not(q(g(var(0), d)))) ==>");
    assert!(out.closed, "{got:?}");
    assert!(got.iter().any(|t| t == "d" || t == "c"), "{got:?}");
}

/// Two-sided matching unifies: `q(g(x, x))` and `q(g(y, c))` give `x := c` (the shape of TPTP
/// `SET043p1`).
#[test]
fn std_gamma_two_sided_unifies() {
    let (_, out, got) = run_std(
        "all<Any>(or(q(g(var(0), c)), q(g(var(0), var(0))))), \
         all<Any>(or(not(q(g(var(0), c))), not(q(g(var(0), var(0)))))) ==>",
    );
    assert!(out.closed, "{got:?}");
    assert!(got.iter().all(|t| t == "c"), "{got:?}");
}

/// Only closed instances: `q(y)` against `q(f(x))` binds `y` to a term with the other formula's
/// variable, which is no instance.
#[test]
fn std_gamma_two_sided_closed_only() {
    let (_, out, got) = run_std("all<Any>(q(f(var(0)))), all<Any>(not(q(var(0)))) ==>");
    assert!(!out.closed);
    assert!(got.is_empty(), "{got:?}");
}

/// A trigger with an existential variable is unified with terms of other quantified formulas:
/// `q(g(x, y))` of `\forall x. \exists y. not q(g(x, y))` with `q(g(c, z))` gives `x := c`
/// (KeY's `NEEDS_UNIFY`; the shape of TPTP `PUZ001p1`).
#[test]
fn std_gamma_existential_trigger_unifies() {
    let (_, out, got) =
        run_std("all<Any>(exists<Any>(not(q(g(var(1), var(0)))))), all<Any>(q(g(c, var(0)))) ==>");
    assert!(out.closed, "{got:?}");
    assert_eq!(got.first().map(String::as_str), Some("c"), "{got:?}");
}

/// ... but it does not match closed terms: no closed term names the witness `y`.
#[test]
fn std_gamma_existential_trigger_not_against_closed_terms() {
    let (_, out, got) = run_std("all<Any>(exists<Any>(not(q(g(var(1), var(0)))))), q(g(c, d)) ==>");
    assert!(!out.closed);
    assert!(got.is_empty(), "{got:?}");
}

/// The prediction reads every variable the trigger's match bound, not only the instantiated one
/// (KeY's `Instantiation.record`): the match `x := c, y := d` of `q(g(x, y))` makes the instance
/// `x := c` close the goal, while with `y` unread it would look like a split, which
/// `nonSplitting` rules out.
#[test]
fn std_gamma_predicts_with_the_whole_match() {
    let (_, out, got) = run_std(
        "\\settings { quantifierSplitting = nonSplitting; } q(c), r(d), \
         all<Any>(all<Any>(or(or(not(q(var(1))), not(r(var(0)))), q(g(var(1), var(0)))))) \
         ==> q(g(c, d))",
    );
    assert!(out.closed, "{got:?}");
    assert_eq!(got.first().map(String::as_str), Some("c"), "{got:?}");
}

#[test]
fn std_gamma_is_automatic() {
    let th = load("==> p0");
    let costs = CompiledCosts::new(&th);
    let all_left = th.rule_named("allLeft").unwrap();
    assert!(costs.is_automatic(all_left) && costs.instantiates(all_left));
    // `nnf_ex2all` moves an existential formula of the succedent to the antecedent
    let ex_right = th.rule_named("exRight").unwrap();
    assert!(!costs.is_automatic(ex_right));
}

/// Instances come from matching the triggers: `q(f(x))` yields `d` from `q(f(d))`, but nothing
/// from `r(c)`.
#[test]
fn std_gamma_instances_come_from_triggers() {
    let (_, out, got) = run_std("all<Any>(q(f(var(0)))), r(c) ==> q(f(d))");
    assert!(out.closed, "{got:?}");
    assert_eq!(got, ["d"]);
}

/// A trigger below the top of a term (`f(x)` in `f(f(c))`), and a chain of instances.
#[test]
fn std_gamma_chains() {
    let (_, out, got) = run_std("all<Any>(imp(q(var(0)), q(f(var(0))))), q(c) ==> q(f(f(c)))");
    assert!(out.closed, "{got:?}");
    assert!(got.iter().all(|t| t == "c" || t == "f(c)"), "{got:?}");
}

/// A prefix of two quantifiers is instantiated one at a time, the outer variable first.
#[test]
fn std_gamma_two_variables() {
    let (_, out, got) = run_std("all<Any>(all<Any>(q(g(var(1), var(0))))) ==> q(g(c, d))");
    assert!(out.closed, "{got:?}");
    assert_eq!(got, ["c", "d"]);
}

/// Terms below binders of the goal are matched if they are closed.
#[test]
fn std_gamma_matches_below_binders() {
    let (_, out, got) = run_std("all<Any>(q(f(var(0)))) ==> exists<Any>(and(q(f(c)), r(var(0))))");
    assert!(
        got.iter().any(|i: &String| i == "c"),
        "{} {got:?}",
        out.closed
    );
}

/// An existential formula of the succedent is instantiated after `nnf_ex2all` moved it to the
/// antecedent (`exRight` is not automatic, as in KeY).
#[test]
fn std_succedent_exists_goes_through_the_antecedent() {
    let (th, out, got) = run_std("q(c) ==> exists<Any>(q(var(0)))");
    assert!(out.closed, "{got:?}");
    assert_eq!(got, ["c"]);
    let rules: Vec<_> = (0..out.tree.num_steps())
        .map(|i| {
            let app = out
                .tree
                .step(dale_logic::StepId::from_usize(i))
                .application();
            th.name(th.info[app.rule as usize].name).to_string()
        })
        .collect();
    assert!(
        rules.iter().any(|i: &String| i == "nnf_ex2all"),
        "{rules:?}"
    );
}

/// With the theory's own costs, too, the instances are the same in every mode (the trigger and
/// match caches belong to a worker and its pool).
#[test]
fn std_gamma_agrees_across_modes() {
    let seq =
        "all<Any>(imp(q(var(0)), q(f(var(0))))), q(c), and(p0, p1) ==> q(f(f(c))), and(p1, p0)";
    let mut want = None;
    for (incremental, threads) in [(true, 1), (false, 1), (true, 4), (false, 3)] {
        let mut th = load(seq);
        let s = th.problem.clone().unwrap();
        let costs = CompiledCosts::new(&th);
        let cfg = Config {
            incremental,
            threads,
            ..cfg()
        };
        let out = prove_theory(&mut th, &costs, s, &cfg);
        assert!(out.closed, "incremental {incremental}, {threads} threads");
        let got = instances(&th, &out);
        match &want {
            None => want = Some(got),
            Some(w) => assert_eq!(&got, w, "incremental {incremental}, {threads} threads"),
        }
    }
}

/// The predicted cost ranks the instances (KeY's E2): `d` closes the goal (both literals of the
/// instance are refuted: cost -3000), `c` would only add `r(c)` (cost 0), so `d` comes first
/// although `c` is found first.
#[test]
fn std_gamma_prefers_the_closing_instance() {
    let (_, out, got) = run_std("all<Any>(or(not(q(var(0))), r(var(0)))), q(c), q(d) ==> r(d)");
    assert!(out.closed, "{got:?}");
    assert_eq!(got, ["d"]);
}

/// An instance whose clauses the goal already proves is useless and never applied: `c` makes
/// `q(c)` true. `d` adds `q(d)`, after which nothing is left to do.
#[test]
fn std_gamma_drops_useless_instances() {
    let (_, out, got) = run_std("all<Any>(or(q(var(0)), r(var(0)))), q(c) ==> r(d)");
    assert!(!out.closed);
    assert_eq!(got, ["d"]);
}

/// `\equality`: an instance that makes a literal `t = t` is useless for its clause (KeY's
/// `EqualityTheorySupport.decideStrippedSelf`): `c` makes `c = c | q(c)` true, `d` leaves the
/// unit `d = c`.
#[test]
fn std_gamma_decides_reflexive_equations() {
    let (_, _, got) = run_std("all<Any>(or(eq(var(0), c), q(var(0)))) ==> q(c), q(d)");
    assert!(!got.iter().any(|i: &String| i == "c"), "{got:?}");
    assert!(got.iter().any(|i: &String| i == "d"), "{got:?}");
}

/// Integer declarations: `fi`'s argument is `\preferEnclosing`, so that a trigger `fi(x + 1)` is
/// solved where it meets `fi(t)` (as a sequence read in KeY).
const INT_DECLS: &str = "\\use std::Int::*;
  \\predicates { qi(int); } \\functions { fi(int) -> int; ci -> int; di -> int; }
  \\triggers { \\preferEnclosing fi(0); }";

fn run_int(seq: &str) -> (Theory, Outcome, Vec<String>) {
    let mut th = prop_problem_with(
        INT_DECLS,
        &format!("\\use std::FOL::*; \\use std::Eq::*; \\use std::Int::*; {seq}"),
    );
    let s = th.problem.clone().unwrap();
    let costs = CompiledCosts::new(&th);
    let out = prove_theory(&mut th, &costs, s, &cfg());
    let got = instances(&th, &out).into_iter().map(|(_, t)| t).collect();
    (th, out, got)
}

/// Comparisons decided on their own (KeY's `HandleArith`): `3 <= 5` makes the instance `3`
/// useless; `7` refutes both literals, so the prediction says it closes the goal (`Int` has no
/// rules yet to close `7 <= 5`, so the proof does not).
#[test]
fn std_gamma_decides_integer_comparisons() {
    let (_, _, got) = run_int(
        "all<int>(or(leq(var(0), Z(_5(num))), qi(var(0)))) ==> qi(Z(_3(num))), qi(Z(_7(num)))",
    );
    assert!(
        !got.is_empty() && got.iter().all(|t| t == "Z(_7(num))"),
        "{got:?}"
    );
}

/// Comparisons decided from an assumed one: `ci < 5` follows from `ci <= 3`, so the instance
/// `ci` is useless.
#[test]
fn std_gamma_decides_comparisons_from_assumptions() {
    let (_, _, got) = run_int(
        "leq(ci, Z(_3(num))), all<int>(or(lt(var(0), Z(_5(num))), qi(var(0)))) ==> qi(ci), qi(di)",
    );
    assert!(!got.iter().any(|i: &String| i == "ci"), "{got:?}");
    assert!(got.iter().any(|i: &String| i == "di"), "{got:?}");
}

/// Solving (KeY's `solveForVariable`, E6): the trigger `fi(x + 1)` meets `fi(ci)`, and `x + 1 =
/// ci` is solved to `x = ci - 1`.
#[test]
fn std_gamma_solves_affine_indices() {
    let (_, _, got) = run_int("all<int>(qi(fi(add(var(0), Z(_1(num)))))) ==> qi(fi(ci))");
    assert_eq!(
        got.first().map(String::as_str),
        Some("add(ci, Z(negLit(_1(num))))"),
        "{got:?}"
    );
}

/// The tie-break among instances of equal predicted cost (KeY's `PolarityTieBreak`): `c` and `d`
/// both add `p0`, but `d` occurs in two formulas to prove and `c` in one, so `d` comes first,
/// although `c` is found first. After it, `c` is useless.
#[test]
fn std_gamma_breaks_ties_by_connection() {
    let (_, _, got) = run_std("all<Any>(or(q(var(0)), p0)) ==> q(c), q(d), r(d)");
    assert_eq!(got, ["d"]);
}

/// The option `quantifierSplitting` (KeY's quantifier treatment): the instance `c` (from the
/// trigger `f(x)`) splits the goal, as neither `q(f(c))` nor `r(f(c))` is decided. The default
/// allows that (DaLe has no programs yet), as does `free`; `nonSplitting` vetoes it, and `none`
/// turns instantiation off.
#[test]
fn std_gamma_splitting_follows_the_settings() {
    let seq = "all<Any>(or(q(f(var(0))), r(f(var(0))))) ==> q(g(f(c), c))";
    let with = |settings: &str| run_std(&format!("\\settings {{ {settings} }} {seq}")).2;
    assert_eq!(with(""), ["c"]);
    assert_eq!(with("quantifierSplitting = free;"), ["c"]);
    assert!(with("quantifierSplitting = nonSplitting;").is_empty());
    assert!(with("std::FOL::quantifierSplitting = none;").is_empty());
    // a unit instance is not a split
    let (_, out, got) = run_std(&format!(
        "\\settings {{ quantifierSplitting = nonSplitting; }} {}",
        "all<Any>(or(q(var(0)), r(var(0)))) ==> q(c), r(c)"
    ));
    assert!(out.closed, "{got:?}");
    assert_eq!(got, ["c"]);
}

/// `quantifierSplitting = none` also turns off the normalisation of quantified formulas (KeY's
/// `quantifierInstantiatedEnabled`): the existential formula stays in the succedent.
#[test]
fn std_no_quantifier_treatment_keeps_formulas() {
    let (th, out, got) =
        run_std("\\settings { quantifierSplitting = none; } q(c) ==> exists<Any>(q(var(0)))");
    assert!(!out.closed);
    assert!(got.is_empty(), "{got:?}");
    let rules: Vec<_> = (0..out.tree.num_steps())
        .map(|i| {
            let app = out
                .tree
                .step(dale_logic::StepId::from_usize(i))
                .application();
            th.name(th.info[app.rule as usize].name).to_string()
        })
        .collect();
    assert!(
        !rules.iter().any(|i: &String| i == "nnf_ex2all"),
        "{rules:?}"
    );
}

/// `quantifierTriggers = classic`: no tie-break, so of `c` and `d` (see
/// `std_gamma_breaks_ties_by_connection`) the one found first comes first.
#[test]
fn std_gamma_classic_triggers_break_no_ties() {
    let (_, _, got) = run_std(
        "\\settings { quantifierTriggers = classic; } all<Any>(or(q(var(0)), p0)) ==> q(c), q(d), r(d)",
    );
    assert_eq!(got.first().map(String::as_str), Some("c"), "{got:?}");
}
