//! The prover: depth-first over goals, best-first within a goal; sequential, or with parallel
//! workers ([`Config::threads`], see the `parallel` module).

use std::cmp::Ordering;

use dale_logic::{
    NewFormulas, NodeId, ProofTree, Rule, RuleIndex, Sequent, Side, SortCheck, TermPool, ViewId,
    apply_rule_at,
};
use dale_theory::Theory;

use crate::agenda::{Agenda, Offered};
use crate::cache::MatchCache;
use crate::candidate::{Candidate, Env, side_ix};
use crate::cost::{Cost, CostCtx, CostModel, InstCtx};
use crate::history::{FindAt, History, StepRecord};
use crate::matching::InstCache;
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
    /// The number of workers. With more than one, the search runs in parallel (see
    /// [`prove`]) and finds the same proof as with one, as long as it does not run out of steps
    /// or stop at a failure. 0 counts as 1.
    pub threads: usize,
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
            threads: 1,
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
pub(crate) struct Goal {
    pub node: NodeId,
    pub state: State,
    /// The rule applications on the goal's branch, if the cost model needs them.
    pub hist: History,
}

pub(crate) enum State {
    /// The depth at which each formula entered the sequent (per side and position), and the
    /// instances offered on the branch; the candidates are computed when the goal is worked on.
    Births([Vec<u32>; 2], Offered),
    /// Boxed: an agenda is much larger than the births, and goals are moved around.
    Agenda(Box<Agenda>),
}

/// Searches a proof of `root` with the rules of `th` (the theory's pool is used for new terms; with
/// several [`threads`](Config::threads), see [`prove`]).
pub fn prove_theory<C: CostModel + Sync>(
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
///
/// With one [thread](Config::threads), new terms are created in `pool` and the tree's view
/// [`ViewId::ZERO`] is left unset. With more, every worker has a fork of `pool`, and every node of
/// the tree refers to the [view](ProofTree::view_of) of the pool its terms live in; `pool` itself
/// gets no new terms. The tree is the same either way: the same nodes with the same ids, steps and
/// sequents (up to the numbering of the terms created during the search).
pub fn prove<C: CostModel + Sync>(
    pool: &mut TermPool,
    rules: &[Rule],
    costs: &C,
    root: Sequent,
    cfg: &Config,
) -> Outcome {
    // the strategy's own index, of the automatic rules only: the others cost nothing
    let index = RuleIndex::build_filtered(pool, rules, |r| {
        (rules[r as usize].free_svs().is_empty() || costs.instantiates(r)) && costs.is_automatic(r)
    });
    let sh = Shared {
        rules,
        index: &index,
        costs,
        cfg,
    };
    if cfg.threads > 1 {
        return crate::parallel::prove(&sh, pool, root);
    }
    let mut cache = MatchCache::default();
    let state = sh.root_state(pool, &mut cache, &root);
    let mut tree = ProofTree::new(root);
    let mut stack = vec![Goal {
        node: tree.root(),
        state,
        hist: History::default(),
    }];
    let (mut steps, mut stuck, mut out_of_steps) = (0, Vec::new(), false);
    while let Some(g) = stack.pop() {
        if steps >= cfg.max_steps {
            out_of_steps = true;
            break;
        }
        let node = g.node;
        let Some(kids) = sh.step(pool, &mut cache, &mut tree, g, 0) else {
            stuck.push(node);
            if cfg.stop_on_failure {
                break;
            }
            continue;
        };
        steps += 1;
        stack.extend(kids.into_iter().rev());
    }
    Outcome {
        closed: tree.is_proof_closed(),
        tree,
        steps,
        stuck,
        out_of_steps,
    }
}

/// What every worker of a search shares (read-only).
pub(crate) struct Shared<'a, C> {
    pub rules: &'a [Rule],
    /// The strategy's index: the automatic rules only.
    pub index: &'a RuleIndex,
    pub costs: &'a C,
    pub cfg: &'a Config,
}

impl<C: CostModel> Shared<'_, C> {
    fn env<'p>(&'p self, pool: &'p TermPool) -> Env<'p, C> {
        Env {
            pool,
            rules: self.rules,
            index: self.index,
            costs: self.costs,
            age_weight: self.cfg.age_weight,
        }
    }

    /// The state of the root goal.
    pub(crate) fn root_state(
        &self,
        pool: &TermPool,
        cache: &mut MatchCache,
        root: &Sequent,
    ) -> State {
        if self.cfg.incremental {
            State::Agenda(Box::new(Agenda::for_goal(&self.env(pool), cache, root)))
        } else {
            State::Births(
                [
                    vec![0; root.antecedent().len()],
                    vec![0; root.succedent().len()],
                ],
                Offered::default(),
            )
        }
    }

    /// The candidate to apply: `best`, or an instance of one of the open `bases` that is less by
    /// [`Candidate::cmp_key`] (the instantiation phase, see [`CostModel::instances`]).
    /// An instance is born at the depth of the goal it was first offered on (`offered`, the record
    /// of the branch; this goal is at `depth`), not at the birth of its base: see
    /// [`Agenda`]'s offered instances.
    /// An instance of a [volatile](CostModel::is_volatile) rule is only taken if the rule's cost,
    /// with the instance bound, is not [`Cost::TOP`] (KeY's approval of instantiated
    /// applications).
    #[allow(clippy::too_many_arguments)]
    fn instantiate(
        &self,
        pool: &mut TermPool,
        inst_cache: &mut InstCache,
        seq: &Sequent,
        hist: &History,
        mut best: Option<Candidate>,
        bases: &[Candidate],
        offered: &mut Offered,
        depth: u32,
    ) -> Option<Candidate> {
        let mut out = Vec::new();
        for base in bases {
            let rule = &self.rules[base.rule as usize];
            out.clear();
            self.costs.instances(
                pool,
                inst_cache,
                &InstCtx {
                    rule_id: base.rule,
                    rule,
                    seq,
                    find: base.find.as_ref(),
                    bindings: &base.bindings,
                    hist,
                },
                &mut out,
            );
            let volatile = self.costs.is_volatile(base.rule);
            let find = FindAt::of(rule, seq, base.find.as_ref(), &base.bindings);
            for (k, inst) in out.iter().enumerate() {
                if inst.cost.is_top() {
                    continue;
                }
                // offered: its age counts from the first goal of the branch that offered it
                let birth = offered
                    .birth(
                        (base.rule, find.clone(), inst.terms.as_slice().into()),
                        depth,
                    )
                    .max(base.birth);
                let key = inst.cost + Cost(self.cfg.age_weight.saturating_mul(birth as i64));
                // the cheap test first: most instances lose on the key alone
                if best.as_ref().is_some_and(|b| key > b.key) {
                    continue;
                }
                let mut bindings = base.bindings.clone();
                let fits = inst
                    .terms
                    .iter()
                    .all(|&(sv, t)| bindings.set(pool, rule, sv, t).is_ok())
                    && rule.free_svs().iter().all(|&sv| bindings.get(sv).is_some());
                if !fits {
                    continue;
                }
                // the approval: the cost of a volatile rule (its guards, e.g. `no_duplicate_app`)
                // is evaluated again with the instance bound, and vetoes it if it is `TOP`
                if volatile
                    && self
                        .costs
                        .cost(&CostCtx {
                            pool,
                            rule_id: base.rule,
                            rule,
                            seq,
                            find: base.find.as_ref(),
                            bindings: &bindings,
                            hist: Some(hist),
                        })
                        .is_top()
                {
                    continue;
                }
                let c = Candidate {
                    rule: base.rule,
                    find: base.find.clone(),
                    bindings,
                    cost: inst.cost,
                    birth,
                    key,
                    instance: Some(k as u32),
                };
                if best.as_ref().is_none_or(|b| c.cmp_key(b) == Ordering::Less) {
                    best = Some(c);
                }
            }
        }
        best
    }

    /// Applies the best candidate of the open goal `g` of `tree`, whose root is at depth `depth0`
    /// of the whole proof. Returns the children, first branch first, or `None` if the goal has no
    /// candidate (it stays open).
    pub(crate) fn step(
        &self,
        pool: &mut TermPool,
        cache: &mut MatchCache,
        tree: &mut ProofTree,
        mut g: Goal,
        depth0: u32,
    ) -> Option<Vec<Goal>> {
        let seq = tree.sequent(g.node).clone();
        // the depth of the goal in the whole proof identifies the Skolem constants of the step
        let node_depth = depth0 + tree.node(g.node).depth();
        let (best, bases) = {
            let env = self.env(pool);
            match &mut g.state {
                State::Births(births, _) => {
                    rebuild::best(&env, rebuild::all_candidates(&env, &seq, births, &g.hist))
                }
                State::Agenda(ag) => {
                    ag.refresh(&env, &seq, &g.hist, false);
                    let best = ag.best(&env, &seq);
                    if self.cfg.check_agendas {
                        ag.refresh(&env, &seq, &g.hist, true);
                        check_agenda(&env, ag, &seq, &g.hist);
                        let want = ag.best(&env, &seq);
                        assert!(
                            match (&best, &want) {
                                (Some(a), Some(b)) => a.cmp_key(b) == Ordering::Equal,
                                (a, b) => a.is_none() && b.is_none(),
                            },
                            "a postponed cost changed the choice"
                        );
                    }
                    (best, ag.open_bases(&env, &seq))
                }
            }
        };
        let offered = match &mut g.state {
            State::Births(_, o) => o,
            State::Agenda(ag) => &mut ag.offered,
        };
        let best = self.instantiate(
            pool,
            &mut cache.inst,
            &seq,
            &g.hist,
            best,
            &bases,
            offered,
            node_depth,
        )?;
        let rule = &self.rules[best.rule as usize];
        let applied = apply_rule_at(
            pool,
            rule,
            best.rule,
            &seq,
            best.find.as_ref(),
            &best.bindings,
            node_depth as u64,
            self.cfg.checks,
        )
        // a match of a checked rule always applies; anything else is a bug in a lower layer
        .unwrap_or_else(|e| panic!("applying rule {} failed: {e:?}", best.rule));
        let depth = depth0 + tree.node(g.node).depth() + 1;
        let hist = if self.costs.needs_history() {
            let mut hist = std::mem::take(&mut g.hist);
            hist.push(StepRecord {
                rule: best.rule,
                find: FindAt::of(rule, &seq, best.find.as_ref(), &best.bindings),
                inst: best.bindings.instantiation(),
            });
            hist
        } else {
            History::default()
        };
        let n = applied.branches.len();
        let mut kid_states = Vec::with_capacity(n);
        {
            let env = self.env(pool);
            let mut parent = Some(g.state);
            for (i, b) in applied.branches.iter().enumerate() {
                let new = b.new_formulas.as_ref();
                // the last child takes the parent's state, the others a copy
                let st = if i + 1 == n {
                    parent.take().unwrap()
                } else {
                    match parent.as_ref().unwrap() {
                        State::Births(bs, o) => State::Births(bs.clone(), o.clone()),
                        State::Agenda(a) => State::Agenda(a.clone()),
                    }
                };
                let mut st = match st {
                    State::Births(bs, o) => {
                        State::Births(child_births(&seq, &bs, &b.sequent, new, depth), o)
                    }
                    State::Agenda(a) => {
                        State::Agenda(Box::new(a.child(&env, cache, &seq, &b.sequent, new, depth)))
                    }
                };
                let offered = match &mut st {
                    State::Births(_, o) => o,
                    State::Agenda(a) => &mut a.offered,
                };
                if !offered.is_empty() {
                    offered.forget(left(&seq, &b.sequent));
                }
                kid_states.push(st);
            }
        }
        let step = tree
            .apply(g.node, applied.app, ViewId::ZERO, applied.branches)
            .expect("an open goal");
        let kids = tree.step(step).children();
        Some(
            kids.into_iter()
                .zip(kid_states)
                .map(|(node, state)| Goal {
                    node,
                    state,
                    hist: hist.clone(),
                })
                .collect(),
        )
    }
}

/// Panics unless `ag` holds exactly the candidates computed from scratch, with the same costs
/// and keys.
fn check_agenda<C: CostModel>(env: &Env<'_, C>, ag: &Agenda, seq: &Sequent, hist: &History) {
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
    let mut got = ag.candidates(env, seq);
    got.extend(ag.open_bases(env, seq));
    let mut want = rebuild::all_candidates(env, seq, &ag.births(), hist);
    got.sort_by(|a, b| a.cmp_key(b));
    want.sort_by(|a, b| a.cmp_key(b));
    let got: Vec<_> = got.iter().map(summary).collect();
    let want: Vec<_> = want.iter().map(summary).collect();
    assert_eq!(
        got, want,
        "the agenda differs from the candidates computed from scratch"
    );
}

/// The formulas of `parent` that are not in `child`.
fn left<'s>(
    parent: &'s Sequent,
    child: &'s Sequent,
) -> impl Iterator<Item = (Side, dale_logic::TermIdx)> + 's {
    [Side::Antecedent, Side::Succedent]
        .into_iter()
        .flat_map(move |side| {
            let kid = child.semisequent(side);
            parent
                .semisequent(side)
                .iter()
                .filter(move |&&f| !kid.contains(f))
                .map(move |&f| (side, f))
        })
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
