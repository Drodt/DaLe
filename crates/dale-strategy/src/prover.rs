//! The sequential prover: depth-first over goals, best-first within a goal.
//!
//! TODO (step 4 of the strategy design): parallel workers. Each worker owns a pool forked from
//! the theory's, a match cache, its open goals with their agendas, and a proof fragment per goal
//! it received; an idle worker asks for work and gets the owner's oldest goal with its agenda.
//! Fragments are grafted in node order at the end. The proof must be the same for any number of
//! threads (test: identical trees for 1, 2 and 8 threads on the random corpus), which per-goal
//! step budgets make possible; a global budget would make the set of finished goals depend on
//! timing.

use dale_logic::{
    NewFormulas, NodeId, ProofTree, Rule, RuleIndex, Sequent, Side, SortCheck, TermPool, ViewId,
    apply_rule,
};
use dale_theory::Theory;

use crate::agenda::Agenda;
use crate::cache::MatchCache;
use crate::candidate::{Candidate, Env, side_ix};
use crate::cost::CostModel;
use crate::rebuild;

/// Settings of a proof search.
#[derive(Clone, Debug)]
pub struct Config {
    /// At most this many rule applications.
    pub max_steps: usize,
    /// The weight of the age term (see the crate documentation); 0 turns it off.
    ///
    /// TODO: profile carefully whether the default (1, as in KeY) is right, and how it interacts
    /// with the magnitude of the ruleset costs.
    pub age_weight: i64,
    /// Stop at the first goal without candidates: it cannot be closed automatically, so neither
    /// can the proof.
    pub stop_on_failure: bool,
    /// Whether rule applications check the sorts of the terms they build again.
    pub checks: SortCheck,
    /// Keep each goal's [`Agenda`] from its parent's (step 3 of the design). Off, the candidates
    /// are computed from scratch on every goal (step 2), which finds the same proof, slower.
    pub incremental: bool,
    /// For testing: on every goal, compare the agenda with the candidates computed from scratch,
    /// and panic if they differ. Slow.
    pub check_agendas: bool,
}

impl Default for Config {
    fn default() -> Self {
        Config {
            max_steps: 100_000,
            age_weight: 1,
            stop_on_failure: false,
            checks: SortCheck::Skip,
            incremental: true,
            check_agendas: false,
        }
    }
}

/// The result of a proof search.
#[derive(Debug)]
pub struct Outcome {
    pub tree: ProofTree,
    /// Whether the proof is closed.
    pub closed: bool,
    /// Rule applications done.
    pub steps: usize,
    /// Goals where no candidate was left, in the order they were found.
    pub stuck: Vec<NodeId>,
    /// Whether the search stopped at [`Config::max_steps`].
    pub out_of_steps: bool,
}

impl Outcome {
    /// The open goals of the proof (stuck, or not worked on).
    pub fn open(&self) -> usize {
        self.tree.open_goals().len()
    }
}

/// An open goal waiting to be worked on.
struct Goal {
    node: NodeId,
    state: State,
}

enum State {
    /// The depth at which each formula entered the sequent (per side and position); the
    /// candidates are computed when the goal is worked on.
    Births([Vec<u32>; 2]),
    Agenda(Agenda),
}

/// Searches a proof of `root` with the rules of `th` (the theory's pool is used for new terms).
pub fn prove_theory<C: CostModel>(
    th: &mut Theory,
    costs: &C,
    root: Sequent,
    cfg: &Config,
) -> Outcome {
    prove(&mut th.pool, &th.rules, costs, root, cfg)
}

/// Searches a proof of `root`. Goals are worked on depth-first, the first branch of a rule first;
/// on each goal the best candidate of its [`Agenda`] is applied. The rules are indexed anew, with
/// only the automatic ones.
pub fn prove<C: CostModel>(
    pool: &mut TermPool,
    rules: &[Rule],
    costs: &C,
    root: Sequent,
    cfg: &Config,
) -> Outcome {
    // the strategy's own index, of the automatic rules only: the others cost nothing
    let index = RuleIndex::build_filtered(pool, rules, |r| {
        rules[r as usize].free_svs().is_empty() && costs.is_automatic(r)
    });
    let mut cache = MatchCache::default();
    // a macro, not a closure: each use borrows the pool anew
    macro_rules! env {
        ($pool:expr) => {
            Env {
                pool: $pool,
                rules,
                index: &index,
                costs,
                age_weight: cfg.age_weight,
            }
        };
    }
    let state = if cfg.incremental {
        State::Agenda(Agenda::for_goal(&env!(pool), &mut cache, &root))
    } else {
        State::Births([
            vec![0; root.antecedent().len()],
            vec![0; root.succedent().len()],
        ])
    };
    let mut tree = ProofTree::new(root);
    let mut stack = vec![Goal {
        node: tree.root(),
        state,
    }];
    let (mut steps, mut stuck, mut out_of_steps) = (0, Vec::new(), false);
    while let Some(mut g) = stack.pop() {
        if steps >= cfg.max_steps {
            out_of_steps = true;
            break;
        }
        let seq = tree.sequent(g.node).clone();
        let best = {
            let env = env!(pool);
            match &mut g.state {
                State::Births(births) => rebuild::best(rebuild::all_candidates(&env, &seq, births)),
                State::Agenda(ag) => {
                    if cfg.check_agendas {
                        check_agenda(&env, ag, &seq);
                    }
                    ag.best(&seq)
                }
            }
        };
        let Some(best) = best else {
            stuck.push(g.node);
            if cfg.stop_on_failure {
                break;
            }
            continue;
        };
        let rule = &rules[best.rule as usize];
        let applied = apply_rule(
            pool,
            rule,
            best.rule,
            &seq,
            best.find.as_ref(),
            &best.bindings,
            cfg.checks,
        )
        // a match of a checked rule always applies; anything else is a bug in a lower layer
        .unwrap_or_else(|e| panic!("applying rule {} failed: {e:?}", best.rule));
        steps += 1;
        let depth = tree.node(g.node).depth() + 1;
        let n = applied.branches.len();
        let mut kid_states = Vec::with_capacity(n);
        {
            let env = env!(pool);
            let mut parent = Some(g.state);
            for (i, b) in applied.branches.iter().enumerate() {
                let new = b.new_formulas.as_ref();
                // the last child takes the parent's state, the others a copy
                let st = if i + 1 == n {
                    parent.take().unwrap()
                } else {
                    match parent.as_ref().unwrap() {
                        State::Births(bs) => State::Births(bs.clone()),
                        State::Agenda(a) => State::Agenda(a.clone()),
                    }
                };
                kid_states.push(match st {
                    State::Births(bs) => {
                        State::Births(child_births(&seq, &bs, &b.sequent, new, depth))
                    }
                    State::Agenda(a) => {
                        State::Agenda(a.child(&env, &mut cache, &seq, &b.sequent, new, depth))
                    }
                });
            }
        }
        let step = tree
            .apply(g.node, applied.app, ViewId::ZERO, applied.branches)
            .expect("an open goal");
        let kids: Vec<NodeId> = tree.step(step).children().into_iter().collect();
        for (node, state) in kids.into_iter().zip(kid_states).rev() {
            stack.push(Goal { node, state });
        }
    }
    Outcome {
        closed: tree.is_proof_closed(),
        tree,
        steps,
        stuck,
        out_of_steps,
    }
}

/// Panics unless `ag` holds exactly the candidates computed from scratch, with the same costs
/// and keys.
fn check_agenda<C: CostModel>(env: &Env<'_, C>, ag: &Agenda, seq: &Sequent) {
    let summary = |c: &Candidate| {
        (
            c.rule,
            c.find.clone(),
            c.bindings.matched().to_vec(),
            c.cost,
            c.birth,
            c.key,
        )
    };
    let mut got = ag.candidates(seq);
    let mut want = rebuild::all_candidates(env, seq, &ag.births());
    got.sort_by(|a, b| a.cmp_key(b));
    want.sort_by(|a, b| a.cmp_key(b));
    let got: Vec<_> = got.iter().map(summary).collect();
    let want: Vec<_> = want.iter().map(summary).collect();
    assert_eq!(
        got, want,
        "the agenda differs from the candidates computed from scratch"
    );
}

/// The births of a child's formulas: those the step put in are born at `depth`, the others keep
/// their birth in the parent. The formulas a child keeps are a subsequence of the parent's, in
/// the same order, so one pass over both sides finds them.
fn child_births(
    parent: &Sequent,
    births: &[Vec<u32>; 2],
    child: &Sequent,
    new: Option<&[NewFormulas; 2]>,
    depth: u32,
) -> [Vec<u32>; 2] {
    [Side::Antecedent, Side::Succedent].map(|side| {
        let k = side_ix(side);
        let (old, kid) = (parent.semisequent(side), child.semisequent(side));
        let fresh = |i: usize| {
            new.is_some_and(|n| {
                let i = i as u32;
                n[k].inserted.contains(&i) || n[k].appended.contains(&i)
            })
        };
        let mut out = Vec::with_capacity(kid.len());
        let mut j = 0;
        for (i, &f) in kid.iter().enumerate() {
            if !fresh(i) {
                // skip the removed or replaced formulas of the parent
                while j < old.len() && old[j] != f {
                    j += 1;
                }
                if j < old.len() {
                    out.push(births[k][j]);
                    j += 1;
                    continue;
                }
            }
            out.push(depth);
        }
        out
    })
}
