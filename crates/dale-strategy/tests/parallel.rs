//! Parallel search (step 4) finds the proof of the sequential prover, node for node, for any
//! number of workers.

mod common;

use common::*;
use std::sync::atomic::{AtomicUsize, Ordering};

use dale_logic::{NodeId, ProofTree, StepId, TermPool, ViewId};
use dale_strategy::*;
use dale_theory::Theory;

/// The tree as text: per node its parent, label, depth and sequent; per step its node, rule,
/// positions and instantiation. Terms are printed, since their indices depend on the pool.
fn describe(th: &Theory, out: &Outcome, pool_of: impl Fn(NodeId) -> TermPool) -> Vec<String> {
    let t: &ProofTree = &out.tree;
    let names = th.names();
    let mut lines = Vec::new();
    for i in 0..t.num_nodes() {
        let id = NodeId::from_usize(i);
        let n = t.node(id);
        let pool = pool_of(id);
        lines.push(format!(
            "node {i} parent {:?} label {:?} depth {}: {}",
            n.parent().map(|p| p.index()),
            n.label(),
            n.depth(),
            pool.show_sequent(names, n.sequent())
        ));
    }
    for i in 0..t.num_steps() {
        let s = t.step(StepId::from_usize(i));
        let a = s.application();
        // the instantiation's terms are in the pool of the node the step was applied to
        let pool = pool_of(s.node());
        let inst: Vec<String> = a
            .inst
            .svs
            .iter()
            .map(|v| v.map_or("-".into(), |t| pool.show_term(names, t).to_string()))
            .collect();
        lines.push(format!(
            "step {i} at {} rule {} find {:?} assumes {:?} inst {inst:?}",
            s.node().index(),
            a.rule,
            a.find,
            a.assumes
        ));
    }
    lines
}

/// Proves `seq` sequentially and with each number of `threads`, and compares the trees, the
/// stuck goals and the outcome.
fn same_proof_in_parallel<C: CostModel + Sync>(
    extra: &str,
    seq: &str,
    costs: impl FnOnce(&Theory) -> C,
    base: &Config,
    threads: &[usize],
) -> Outcome {
    let mut th = prop_problem_with(extra, seq);
    let s = th.problem.clone().unwrap();
    let costs = costs(&th);
    let one = prove_theory(&mut th, &costs, s.clone(), base);
    assert!(!one.out_of_steps, "{seq}: raise the step budget");
    // the sequential tree's terms are in the theory's pool, which forks leave as it is
    let want = {
        let snap = th.pool.fork().freeze();
        describe(&th, &one, |_| snap.thaw())
    };
    for &n in threads {
        let cfg = Config {
            threads: n,
            ..base.clone()
        };
        let par = prove_theory(&mut th, &costs, s.clone(), &cfg);
        let got = describe(&th, &par, |id| {
            par.tree.view_of(id).expect("views are set").thaw()
        });
        assert_eq!(got.len(), want.len(), "{seq}, {n} threads");
        for (g, w) in got.iter().zip(&want) {
            assert_eq!(g, w, "{seq}, {n} threads");
        }
        assert_eq!(par.closed, one.closed);
        assert_eq!(par.steps, one.steps);
        assert_eq!(par.stuck, one.stuck);
        assert!(!par.out_of_steps);
        HANDOVERS.fetch_add(handovers(&par.tree), Ordering::Relaxed);
    }
    one
}

/// Goals handed over in all parallel searches so far.
static HANDOVERS: AtomicUsize = AtomicUsize::new(0);

/// The goals a parallel search handed over: the tree has a view per fragment, and the root's
/// fragment is view 0.
fn handovers(t: &ProofTree) -> usize {
    (1..)
        .take_while(|&v| t.view(ViewId::from_u32(v)).is_some())
        .count()
}

fn random_sequent(r: &mut Rng, formulas: u64, depth: u32) -> String {
    let side = |r: &mut Rng| {
        (0..r.below(formulas) + 1)
            .map(|_| random_formula(r, depth).text())
            .collect::<Vec<_>>()
            .join(", ")
    };
    let a = side(r);
    let s = side(r);
    format!("{a} ==> {s}")
}

fn table(th: &Theory) -> RulesetCosts {
    RulesetCosts::from_table(th, &TABLE)
}

/// Skolem constants are named by the depth of the goal in the whole proof, so a parallel search
/// makes the same ones as the sequential search, and sibling branches reuse them.
#[test]
fn skolem_constants_do_not_depend_on_scheduling() {
    let base = Config {
        max_steps: 10_000,
        ..Config::default()
    };
    let costs = |th: &Theory| {
        let mut t = TABLE.to_vec();
        t.push(("delta", Cost(-7000)));
        RulesetCosts::from_table(th, &t)
    };
    let all = |i| format!("all<Any>(p{i})");
    let seq = format!(
        "\\use std::FOL::*; ==> and(and({}, {}), and({}, {})), and({}, {})",
        all(0),
        all(1),
        all(2),
        all(3),
        all(0),
        all(1)
    );
    let out = same_proof_in_parallel("", &seq, costs, &base, &[2, 3, 8, 8]);
    assert!(!out.closed);
    // the stuck goals, as text
    let mut th = prop_problem(&seq);
    let s = th.problem.clone().unwrap();
    let c = costs(&th);
    let one = prove_theory(&mut th, &c, s, &base);
    let stuck: Vec<String> = one
        .stuck
        .iter()
        .map(|&g| {
            th.pool
                .show_sequent(th.names(), one.tree.sequent(g))
                .to_string()
        })
        .collect();
    // Skolem constants are fresh on their branch (`sk_4_0` next to `sk_2_0`), and sibling
    // branches reuse the numbers (`sk_2_0` for `p0` and for `p1`)
    let s = |a: &str| format!("subst<Any, Formula>({a})");
    assert_eq!(
        stuck,
        [
            format!(" ==> {}", s("sk_2_0, p0")),
            format!(" ==> {}", s("sk_2_0, p1")),
            format!(" ==> {}, {}", s("sk_4_0, p2"), s("sk_2_0, p0")),
            format!(" ==> {}, {}", s("sk_4_0, p3"), s("sk_2_0, p0")),
            format!(" ==> {}, {}", s("sk_4_0, p2"), s("sk_2_0, p1")),
            format!(" ==> {}, {}", s("sk_4_0, p3"), s("sk_2_0, p1")),
        ]
    );
}

/// The random corpus of the agenda tests, with 1 (the sequential prover again), 2 and 8
/// workers.
#[test]
fn random_sequents() {
    let base = Config {
        max_steps: 3_000,
        ..Config::default()
    };
    let mut r = Rng(0x2545_F491_4F6C_DD1D);
    let mut closed = 0;
    for _ in 0..120 {
        let seq = random_sequent(&mut r, 3, 3);
        closed += same_proof_in_parallel("", &seq, table, &base, &[2, 8]).closed as u32;
    }
    assert!(closed > 10 && closed < 110, "{closed} of 120 closed");
}

/// Larger goals, which branch often, so that goals are handed over many times; each one is
/// searched several times, to meet different timings.
#[test]
fn branching_goals() {
    let base = Config {
        max_steps: 200_000,
        ..Config::default()
    };
    let mut r = Rng(0x9E37_79B9_7F4A_7C15);
    for _ in 0..12 {
        let seq = random_sequent(&mut r, 8, 4);
        same_proof_in_parallel("", &seq, table, &base, &[2, 3, 8, 8, 8]);
    }
    // the test is about something: goals did travel (about 500 handovers when written)
    let n = HANDOVERS.load(Ordering::Relaxed);
    assert!(n > 100, "{n} handovers");
}

/// With the theory's own costs (`replace_known_*` automatic), and with checked agendas or the
/// agendas computed from scratch.
#[test]
fn compiled_costs_and_modes() {
    let extra = "\\rulesets { override beta { 0 } }";
    let mut r = Rng(0x0123_4567_89AB_CDEF);
    for i in 0..30 {
        let seq = random_sequent(&mut r, 5, 4);
        let base = Config {
            max_steps: 200_000,
            check_agendas: i % 3 == 1,
            incremental: i % 3 != 2,
            ..Config::default()
        };
        same_proof_in_parallel(extra, &seq, CompiledCosts::new, &base, &[2, 4]);
    }
}

/// Costs that read the sequent or the history (see the agenda tests): the same proofs with 2 and
/// 8 workers, from scratch and with agendas.
#[test]
fn volatile_costs() {
    let mut r = Rng(0x0F0F_1E1E_2D2D_3C3C);
    for (i, extra) in VOLATILE.iter().enumerate() {
        for k in 0..20 {
            let seq = random_sequent(&mut r, 5, 4);
            let base = Config {
                max_steps: 200_000,
                incremental: k % 2 == 0,
                check_agendas: i == 0 && k % 4 == 0,
                ..Config::default()
            };
            same_proof_in_parallel(extra, &seq, CompiledCosts::new, &base, &[2, 8]);
        }
    }
}

/// A search that stops early still gives a consistent outcome: stopped at a stuck goal, or out
/// of steps.
#[test]
fn early_stops() {
    let mut r = Rng(0x5555_AAAA_5555_AAAA);
    let seq = loop {
        let seq = random_sequent(&mut r, 8, 4);
        let mut th = prop_problem(&seq);
        let s = th.problem.clone().unwrap();
        let costs = table(&th);
        let out = prove_theory(&mut th, &costs, s, &Config::default());
        if !out.closed && out.steps > 200 {
            break seq;
        }
    };
    let mut th = prop_problem(&seq);
    let s = th.problem.clone().unwrap();
    let costs = table(&th);
    let cfg = Config {
        threads: 4,
        stop_on_failure: true,
        ..Config::default()
    };
    let out = prove_theory(&mut th, &costs, s.clone(), &cfg);
    assert!(!out.closed && !out.stuck.is_empty());
    let cfg = Config {
        threads: 4,
        max_steps: 50,
        ..Config::default()
    };
    let out = prove_theory(&mut th, &costs, s, &cfg);
    assert!(out.out_of_steps && !out.closed);
    // workers check the budget between steps, so each may overshoot by one
    assert!(
        out.steps >= 50 && out.steps <= 50 + 4,
        "{} steps",
        out.steps
    );
}
