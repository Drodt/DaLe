//! Benchmark of the best-first prover on propositional problems, with the rules of
//! `RustyDL.theokey` and the stand-in ruleset costs of the tests.
//!
//! Workloads (each one problem `==> f`):
//! * `conj200`: the conjunction of 200 random formulas of depth 5 over 8 atoms, the problem of
//!   phase 2 of `dale-logic`'s `prop_bench` (not a tautology: the search saturates);
//! * `taut50`: the conjunction of the first 50 tautologies among random formulas of depth 5
//!   over 8 atoms (closes; 50 independent subproofs);
//! * `php3`: the pigeonhole principle for 4 pigeons in 3 holes, a tautology whose cut-free proofs
//!   are exponential: a stress test with about 1.8 million steps.
//!
//! `prove_bench [--rounds N] [--warmup N] [--only NAME] [--scratch] [--compiled | --native]
//! [--cost-stats] [--threads N] [--emit DIR]`:
//! `--scratch` computes the candidates of every goal from scratch (step 2) instead of keeping
//! agendas; `--compiled` uses the theory's own costs ([`CompiledCosts`]) with `beta` overridden
//! to 0 instead of the table (which also makes `replace_known_*` automatic); `--native` uses the
//! same costs written by hand in Rust ([`NativeCosts`]), the baseline for the compiled ones;
//! `--threads` searches with N workers (step 4; the default is 1); `--cost-stats` also counts
//! the cost computations of one extra round and times them (minus the cost of reading the clock,
//! measured beforehand); `--emit` writes every problem as a DaLe `.theokey` file and as a KeY
//! `.key` file (the same formula), and exits.

#[path = "../../dale-logic/tests/workload/mod.rs"]
#[allow(unused_imports)]
mod workload;

use std::path::PathBuf;
use std::sync::atomic::{AtomicU64, Ordering::Relaxed};
use std::time::{Duration, Instant};

use dale_logic::{OpDeclId, PosInTerm, Replace, Side, TermIdx, TermPool, instance_is};

use dale_strategy::*;
use dale_theory::Theory;
use workload::{F, conjoin, corpus};

const TABLE: [(&str, Cost); 4] = [
    ("closure", Cost(-15000)),
    ("concrete", Cost(-11000)),
    ("alpha", Cost(-7000)),
    ("beta", Cost(0)),
];

struct Problem {
    name: &'static str,
    atoms: usize,
    f: F,
}

fn disjoin(fs: &[F]) -> F {
    match fs {
        [] => panic!("empty disjunction"),
        [f] => f.clone(),
        _ => {
            let (a, b) = fs.split_at(fs.len() / 2);
            F::Or(Box::new(disjoin(a)), Box::new(disjoin(b)))
        }
    }
}

/// `n + 1` pigeons in `n` holes: if every pigeon is in some hole, two share one. Atom
/// `i * n + j`: pigeon `i` is in hole `j`.
fn pigeonhole(n: usize) -> F {
    let a = |i: usize, j: usize| F::Atom((i * n + j) as u8);
    let every: Vec<F> = (0..=n)
        .map(|i| disjoin(&(0..n).map(|j| a(i, j)).collect::<Vec<_>>()))
        .collect();
    let mut shared = Vec::new();
    for j in 0..n {
        for i in 0..=n {
            for k in i + 1..=n {
                shared.push(F::And(Box::new(a(i, j)), Box::new(a(k, j))));
            }
        }
    }
    F::Imp(Box::new(conjoin(&every)), Box::new(disjoin(&shared)))
}

/// The first `n` tautologies among random formulas of depth `d` from `seed`.
fn tautologies(seed: u64, n: usize, d: u32) -> Vec<F> {
    let mut r = workload::Rng(seed);
    let mut out = Vec::new();
    while out.len() < n {
        let f = workload::random_formula(&mut r, d);
        if f.is_tautology() {
            out.push(f);
        }
    }
    out
}

fn problems() -> Vec<Problem> {
    vec![
        Problem {
            name: "conj200",
            atoms: 8,
            f: conjoin(&corpus(2, 200, 5)),
        },
        Problem {
            name: "php3",
            atoms: 12,
            f: pigeonhole(3),
        },
        Problem {
            name: "taut50",
            atoms: 8,
            f: conjoin(&tautologies(3, 50, 5)),
        },
    ]
}

/// In the prefix syntax of DaLe problems.
fn dale_text(f: &F) -> String {
    match f {
        F::Atom(i) => format!("p{i}"),
        F::Not(a) => format!("not({})", dale_text(a)),
        F::And(a, b) => format!("and({}, {})", dale_text(a), dale_text(b)),
        F::Or(a, b) => format!("or({}, {})", dale_text(a), dale_text(b)),
        F::Imp(a, b) => format!("imp({}, {})", dale_text(a), dale_text(b)),
    }
}

fn dale_file(p: &Problem) -> String {
    let atoms: Vec<String> = (0..p.atoms).map(|i| format!("p{i};")).collect();
    format!(
        "\\module RustyDL;\n\\theory Atoms {{\n  \\use RustyDL::Prop::*;\n  \\predicates {{ {} }}\n}}\n\\problem {{\n  \\use RustyDL::Prop::*;\n  \\use Atoms::*;\n  ==> {}\n}}\n",
        atoms.join(" "),
        dale_text(&p.f)
    )
}

fn key_file(p: &Problem) -> String {
    let atoms: Vec<String> = (0..p.atoms).map(|i| format!("p{i};")).collect();
    format!(
        "\\predicates {{ {} }}\n\\problem {{\n{}\n}}\n",
        atoms.join(" "),
        workload::to_key(&p.f)
    )
}

fn examples_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../dale-syn/examples")
}

fn load(p: &Problem, compiled: bool) -> Theory {
    let mut text = dale_file(p);
    if compiled {
        text = text.replacen(
            "\n}\n\\problem",
            "\n  \\rulesets { override beta { 0 } }\n}\n\\problem",
            1,
        );
    }
    Theory::load_text(examples_dir().join(format!("{}.theokey", p.name)), text)
        .unwrap_or_else(|e| panic!("{}: {e}", p.name))
}

/// The costs of `CompiledCosts` on these theories (`RustyDL.theokey` with `beta` at 0), written
/// by hand: the table values, and `replace_known_*` as in the theory's `known_base`.
struct NativeCosts {
    by_rule: Vec<Option<Cost>>,
    left: u32,
    right: u32,
    and: OpDeclId,
    or: OpDeclId,
    not: OpDeclId,
    imp: OpDeclId,
    equiv: OpDeclId,
}

impl NativeCosts {
    fn new(th: &Theory) -> Self {
        let table = [
            ("closure", Cost(-15000)),
            ("concrete", Cost(-11000)),
            ("alpha", Cost(-7000)),
            ("beta", Cost(0)),
        ];
        let t = RulesetCosts::from_table(th, &table);
        let op = |n: &str| th.ops_named(n)[0];
        NativeCosts {
            by_rule: (0..th.rules.len() as u32).map(|r| t.rule_cost(r)).collect(),
            left: th.rule_named("replace_known_left").unwrap(),
            right: th.rule_named("replace_known_right").unwrap(),
            and: op("and"),
            or: op("or"),
            not: op("not"),
            imp: op("imp"),
            equiv: op("equiv"),
        }
    }

    /// `(maxDPath in the succedent, in the antecedent)`.
    fn max_d_path(&self, pool: &TermPool, t: TermIdx) -> (i64, i64) {
        let d = pool[pool.op_of(t)].decl();
        let s = pool.subs_of(t);
        let f = |t| self.max_d_path(pool, t);
        if d == self.not {
            let (p, n) = f(s[0]);
            return (n, p);
        }
        if d != self.and && d != self.or && d != self.imp && d != self.equiv {
            return (1, 1);
        }
        let ((ap, an), (bp, bn)) = (f(s[0]), f(s[1]));
        if d == self.and {
            (ap + bp, an.max(bn))
        } else if d == self.or {
            (ap.max(bp), an + bn)
        } else if d == self.imp {
            (an.max(bp), ap + bn)
        } else {
            ((ap + bp).max(an + bn), (an + bp).max(ap + bn))
        }
    }
}

impl CostModel for NativeCosts {
    fn is_automatic(&self, rule: u32) -> bool {
        rule == self.left || rule == self.right || self.by_rule[rule as usize].is_some()
    }

    fn cost(&self, cx: &CostCtx<'_>) -> Cost {
        if cx.rule_id != self.left && cx.rule_id != self.right {
            return self.by_rule[cx.rule_id as usize].unwrap_or(Cost::TOP);
        }
        let pool = cx.pool;
        let p = cx.find.unwrap();
        let (aside, aix) = cx.bindings.matched()[0];
        if aside == p.side && aix as usize == p.index {
            return Cost::TOP;
        }
        let formula = cx.seq.get(p.side, p.index).unwrap();
        let find = p.term_pos.sub_term(pool, formula).unwrap();
        let Replace::Term(t) = cx.rule.goals()[0].replace else {
            unreachable!()
        };
        if instance_is(pool, cx.rule, cx.bindings, t, find) {
            return Cost::TOP;
        }
        let (pos, neg) = self.max_d_path(pool, formula);
        let d = if p.side == Side::Succedent { pos } else { neg };
        let mut c = -5000 + 10 * d;
        if cx.rule_id == self.right {
            let path = p.term_pos.as_slice();
            if let Some((&last, up)) = path.split_last() {
                let parent = PosInTerm::from_path(up).sub_term(pool, formula).unwrap();
                let d = pool[pool.op_of(parent)].decl();
                if (d == self.imp && last == 1) || d == self.equiv {
                    c += 100;
                }
            }
        }
        Cost(c)
    }
}

/// Counts and times the cost computations of another model.
struct Timed<'a, C> {
    inner: &'a C,
    calls: AtomicU64,
    nanos: AtomicU64,
    /// calls of rules whose cost does not depend on the candidate
    const_calls: AtomicU64,
    is_const: Vec<bool>,
}

impl<C: CostModel> CostModel for Timed<'_, C> {
    fn is_automatic(&self, rule: u32) -> bool {
        self.inner.is_automatic(rule)
    }
    fn cost(&self, cx: &CostCtx<'_>) -> Cost {
        let t0 = Instant::now();
        let c = self.inner.cost(cx);
        let e = t0.elapsed().as_nanos() as u64;
        self.calls.fetch_add(1, Relaxed);
        self.nanos.fetch_add(e, Relaxed);
        if self.is_const[cx.rule_id as usize] {
            self.const_calls.fetch_add(1, Relaxed);
        }
        c
    }
}

/// The time of `Instant::now(); elapsed()` alone, in ns.
fn clock_overhead() -> f64 {
    let n = 2_000_000;
    let mut acc = 0u64;
    let t = Instant::now();
    for _ in 0..n {
        let t0 = Instant::now();
        acc += t0.elapsed().as_nanos() as u64;
    }
    std::hint::black_box(acc);
    t.elapsed().as_nanos() as f64 / n as f64
}

/// One search with `costs` wrapped in [`Timed`]; prints the counts.
fn cost_stats<C: CostModel + Sync>(
    th: &mut Theory,
    costs: &C,
    is_const: Vec<bool>,
    cfg: &Config,
    overhead: f64,
) {
    let timed = Timed {
        inner: costs,
        calls: AtomicU64::new(0),
        nanos: AtomicU64::new(0),
        const_calls: AtomicU64::new(0),
        is_const,
    };
    let seq = th.problem.clone().unwrap();
    let t0 = Instant::now();
    let out = prove_theory(th, &timed, seq, cfg);
    let total = t0.elapsed().as_nanos() as f64;
    let calls = timed.calls.load(Relaxed) as f64;
    let net = (timed.nanos.load(Relaxed) as f64 - calls * overhead).max(0.0);
    println!(
        "         cost: {:>9} computations ({:.2} per step, {} of rules with a constant cost), {:>7.1} ns each net of the clock, {:.1}% of the (clocked) search",
        timed.calls.load(Relaxed),
        calls / out.steps.max(1) as f64,
        timed.const_calls.load(Relaxed),
        net / calls.max(1.0),
        100.0 * net / (total - calls * overhead).max(1.0)
    );
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let flag = |n: &str| {
        args.iter()
            .position(|a| a == n)
            .and_then(|i| args.get(i + 1).cloned())
    };
    let rounds: usize = flag("--rounds").map_or(15, |s| s.parse().unwrap());
    let warmup: usize = flag("--warmup").map_or(3, |s| s.parse().unwrap());
    let only = flag("--only");
    if let Some(dir) = flag("--emit") {
        let dir = PathBuf::from(dir);
        std::fs::create_dir_all(&dir).unwrap();
        for p in problems() {
            std::fs::write(dir.join(format!("{}.theokey", p.name)), dale_file(&p)).unwrap();
            std::fs::write(dir.join(format!("{}.key", p.name)), key_file(&p)).unwrap();
        }
        println!("wrote the problems to {}", dir.display());
        return;
    }
    let scratch = args.iter().any(|a| a == "--scratch");
    let native = args.iter().any(|a| a == "--native");
    let compiled = native || args.iter().any(|a| a == "--compiled");
    let stats = args.iter().any(|a| a == "--cost-stats");
    let overhead = if stats { clock_overhead() } else { 0.0 };
    if stats {
        println!("reading the clock twice: {overhead:.1} ns");
    }
    let threads: usize = flag("--threads").map_or(1, |s| s.parse().unwrap());
    let cfg = Config {
        max_steps: 10_000_000,
        incremental: !scratch,
        threads,
        ..Config::default()
    };
    println!(
        "DaLe best-first prover ({}, {threads} thread(s)), {rounds} rounds after {warmup} warm-up rounds",
        if scratch {
            "step 2: candidates computed from scratch on every goal"
        } else {
            "step 3: incremental agendas"
        }
    );
    for p in problems() {
        if only.as_deref().is_some_and(|o| o != p.name) {
            continue;
        }
        let mut times = Vec::new();
        let mut first = None;
        for r in 0..rounds + warmup {
            // loading is not timed; every round starts from a fresh pool
            let mut th = load(&p, compiled);
            let seq = th.problem.clone().unwrap();
            let (t0, out);
            if native {
                let costs = NativeCosts::new(&th);
                t0 = Instant::now();
                out = prove_theory(&mut th, &costs, seq, &cfg);
            } else if compiled {
                let costs = CompiledCosts::new(&th);
                t0 = Instant::now();
                out = prove_theory(&mut th, &costs, seq, &cfg);
            } else {
                let costs = RulesetCosts::from_table(&th, &TABLE);
                t0 = Instant::now();
                out = prove_theory(&mut th, &costs, seq, &cfg);
            }
            let e = t0.elapsed();
            let stats = (out.closed, out.steps, out.tree.num_nodes(), out.open());
            match first {
                None => first = Some(stats),
                Some(s) => assert_eq!(s, stats, "{}: a different proof", p.name),
            }
            if r >= warmup {
                times.push(e);
            }
        }
        times.sort();
        let (closed, steps, nodes, open) = first.unwrap();
        let best: Duration = times[0];
        let med = times[times.len() / 2];
        println!(
            "{:<8} closed {:<5} {:>8} steps {:>8} nodes {:>6} open   best {:>10.3} ms  median {:>10.3} ms  {:>8.1} ns/step (best)",
            p.name,
            closed,
            steps,
            nodes,
            open,
            best.as_secs_f64() * 1e3,
            med.as_secs_f64() * 1e3,
            best.as_nanos() as f64 / steps.max(1) as f64
        );
        if stats {
            let mut th = load(&p, compiled);
            if native {
                let costs = NativeCosts::new(&th);
                let is_const = (0..th.rules.len() as u32)
                    .map(|r| r != costs.left && r != costs.right)
                    .collect();
                cost_stats(&mut th, &costs, is_const, &cfg, overhead);
            } else if compiled {
                let costs = CompiledCosts::new(&th);
                let is_const = (0..th.rules.len() as u32)
                    .map(|r| costs.const_cost(r).is_some())
                    .collect();
                cost_stats(&mut th, &costs, is_const, &cfg, overhead);
            } else {
                let costs = RulesetCosts::from_table(&th, &TABLE);
                let is_const = vec![true; th.rules.len()];
                cost_stats(&mut th, &costs, is_const, &cfg, overhead);
            }
        }
    }
}
