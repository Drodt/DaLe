//! Regression tests for the instantiation of quantifiers (`gamma` of `std::FOL`), after the
//! examples E1–E8 run in KeY (BEST triggers, the default quantifier treatment) for the gamma
//! plan. Each test says what KeY did and where DaLe differs.
//!
//! Not here: E6 and E6b need heaps (`select` and the triggers KeY derives over other heaps;
//! see the heap TODOs in `dale_theory::triggers`).

mod common;

use common::*;
use dale_logic::StepId;
use dale_strategy::*;
use dale_theory::Theory;

const DECLS: &str = "\\predicates { p(Any); q(Any); r(Any); }
  \\functions { a -> Any; b -> Any; c -> Any; d -> Any; f(Any) -> Any; g(Any) -> Any; }";

/// Integers: `fi`'s argument is `\preferEnclosing`, a stand-in for KeY's `seqGet` index.
const INT_DECLS: &str = "\\use std::Int::*;
  \\predicates { pi(int); } \\functions { fi(int) -> int; }
  \\triggers { \\preferEnclosing fi(0); }";

struct Run {
    th: Theory,
    out: Outcome,
}

impl Run {
    fn new(decls: &str, uses: &str, seq: &str, max_steps: usize) -> Self {
        let mut th = prop_problem_with(
            decls,
            &format!("\\use std::FOL::*; \\use std::Eq::*; {uses} {seq}"),
        );
        let s = th.problem.clone().unwrap();
        let costs = CompiledCosts::new(&th);
        let cfg = Config {
            max_steps,
            stop_on_failure: true,
            ..Config::default()
        };
        let out = prove_theory(&mut th, &costs, s, &cfg);
        Run { th, out }
    }

    fn fol(seq: &str) -> Self {
        Self::new(DECLS, "", seq, 2000)
    }

    fn int(seq: &str) -> Self {
        Self::new(INT_DECLS, "\\use std::Int::*;", seq, 2000)
    }

    /// The names of the applied rules, in order.
    fn rules(&self) -> Vec<String> {
        (0..self.out.tree.num_steps())
            .map(|i| {
                let app = self.out.tree.step(StepId::from_usize(i)).application();
                self.th
                    .name(self.th.info[app.rule as usize].name)
                    .to_string()
            })
            .collect()
    }

    /// The instances of `allLeft`, in order.
    fn instances(&self) -> Vec<String> {
        let all_left = self.th.rule_named("allLeft").unwrap();
        (0..self.out.tree.num_steps())
            .map(|i| self.out.tree.step(StepId::from_usize(i)).application())
            .filter(|app| app.rule == all_left)
            .map(|app| {
                let r = &self.th.rules[app.rule as usize];
                let t = app.inst.svs[r.free_svs()[0].0 as usize].unwrap();
                self.th.pool.show_term(self.th.names(), t).to_string()
            })
            .collect()
    }
}

/// E1, a chain: `c` gives `p(f(c))`, then `f(c)` closes the goal. KeY: `t=c`, then `t=f(c)`;
/// closed.
#[test]
fn e1_chain() {
    let run = Run::fol("all<Any>(or(not(p(var(0))), p(f(var(0))))), p(c) ==> p(f(f(c)))");
    assert!(run.out.closed);
    assert_eq!(run.instances(), ["c", "f(c)"]);
}

/// E2, the ranking: `b` closes the goal (predicted 0), `a` would split (2), and `d` makes the
/// clause true (-1, never offered). KeY: only `t=b`; closed.
#[test]
fn e2_ranking() {
    let run = Run::fol(
        "all<Any>(or(or(not(p(var(0))), q(var(0))), r(var(0)))), p(a), p(b), p(d), q(d) \
         ==> r(b), r(d), q(b)",
    );
    assert!(run.out.closed);
    assert_eq!(run.instances(), ["b"]);
}

/// E3, a matching loop: every instance `f(g(t)) = f(t)` rewrites to a term that matches again.
/// KeY's loop test does not stop it either: 100 instances `c, g(c), g(g(c)), ...` in 200 steps.
/// TODO: the generation bound (see the crate docs) should stop it.
#[test]
fn e3_matching_loop() {
    let run = Run::new(
        DECLS,
        "",
        "all<Any>(eq(f(g(var(0))), f(var(0)))) ==> p(f(c))",
        200,
    );
    assert!(!run.out.closed);
    let got = run.instances();
    assert!(got.len() >= 90, "{}", got.len());
    let mut want = "c".to_string();
    for t in &got {
        assert_eq!(t, &want);
        want = format!("g({want})");
    }
}

/// E4, two variables: one per step, the outer first. KeY: `t=a`, then `t=b` on `all y. !q(y)`;
/// closed.
#[test]
fn e4_one_variable_per_step() {
    let run = Run::fol("all<Any>(all<Any>(or(not(p(var(1))), not(q(var(0)))))), p(a), q(b) ==> p0");
    assert!(run.out.closed);
    assert_eq!(run.instances(), ["a", "b"]);
}

/// E8, an existential formula of the succedent: `nnf_ex2all` first, then `allLeft` with `c`.
/// KeY: the same; closed.
#[test]
fn e8_succedent_exists() {
    let run = Run::fol("p(c) ==> exists<Any>(p(var(0)))");
    assert!(run.out.closed);
    assert_eq!(run.instances(), ["c"]);
    let rules = run.rules();
    let nnf = rules.iter().position(|r| r == "nnf_ex2all");
    let all_left = rules.iter().position(|r| r == "allLeft");
    assert!(nnf.is_some() && nnf < all_left, "{rules:?}");
}

/// E5a, no solving at the top of a trigger: `1 + x` is never solved against `5`, which would
/// match every integer. KeY: no instance; open.
#[test]
fn e5a_no_solving_at_the_top() {
    let run = Run::int("all<int>(pi(add(Z(_1(num)), var(0)))) ==> pi(Z(_5(num)))");
    assert!(!run.out.closed);
    assert!(run.instances().is_empty());
}

/// E5b, solving below an enclosing match: the trigger `fi(1 + x)` (KeY: `seqGet(s, 1 + i)`)
/// meets `fi(5)`, and `1 + x = 5` is solved to `4`. KeY: `t=4` (at a surcharge for the solved
/// position, see the TODO on origins); open, as here (`Int` has no rules yet to close
/// `fi(5) > 0` from `fi(1 + 4) > 0`).
#[test]
fn e5b_solving_below_a_match() {
    let run = Run::int(
        "all<int>(gt(fi(add(Z(_1(num)), var(0))), Z(_0(num)))) ==> gt(fi(Z(_5(num))), Z(_0(num)))",
    );
    assert_eq!(run.instances(), ["Z(_4(num))"]);
}
