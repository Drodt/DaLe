//! The agenda of a goal: its candidates, kept from goal to goal.
//!
//! An agenda holds every candidate of its goal, as [`rebuild::all_candidates`] would compute it,
//! and the candidate to apply is the least by [`Candidate::cmp_key`]. A child goal's agenda is
//! made from its parent's ([`Agenda::child`]): the candidates that use a formula the step removed
//! are dropped, and only the new formulas are matched. That makes a step cost time in proportion
//! to what it changed, not to the size of the goal.
//!
//! # Formulas
//!
//! Candidates refer to formulas as `(side, TermIdx)`, which names one formula since a side has no
//! duplicates, and not by position, which changes when formulas before it are removed. Positions
//! are looked up when a candidate is handed out ([`Agenda::best`]).
//!
//! The tie-break compares positions, so candidates are ordered by a *label* per formula instead:
//! labels increase along each side, and a formula keeps its label while it stays in the sequent
//! (a step keeps the old formulas of a side in their order). Labels thus order candidates as
//! positions do, and the order key of a candidate does not change. New formulas get labels
//! between those of their neighbours; when there is no room left, the agenda is built anew with
//! fresh labels, which gives the same candidates.
//!
//! # `\assumes`
//!
//! A new formula can complete an old find: `close` matches `\find(==> b)` and then needs `b` in
//! the antecedent. So for rules with `\assumes` the agenda also keeps the *find matches* (the
//! find alone, from [`match_term_find`] or [`match_sequent_find_at`]). When a formula is added,
//! the find matches that may use it are completed against the new sequent ([`match_assumes`],
//! focused on the new formula):
//! * a pattern whose formula the find fixes (`b` in `close`, or a ground pattern) puts its find
//!   match on the *waiting* list of exactly that formula, so a new formula only wakes the find
//!   matches it completes;
//! * any other pattern puts it on the *dormant* list of its rule and pattern, which is looked at
//!   when the rule index says that the pattern may match the new formula
//!   ([`RuleIndex::find_assumes_candidates`]).
//!
//! Rules without find, with `\assumes`, are matched with each new formula through
//! [`RuleIndex::assumes_candidates`] and [`match_no_find_at`].
//!
//! *Keyed* term-find matches ([`TermMatch::keyed`](crate::cache::TermMatch::keyed)), whose
//! `\assumes` formulas are all fixed by the find, are not kept at all: `replace_known_left`
//! matches every subterm, and keeping (and dropping) a waiting entry for each one cost more than
//! the rest of the agenda. Such a match is completed when its formula comes in if its `\assumes`
//! formulas are present; otherwise a later formula `F` that one of them needs finds it again:
//! [`MatchCache`] keeps, per term, a 64-bit Bloom summary of the formulas its keyed matches (and
//! those of its subterms) need, so `F` only walks the old formulas whose summary has the bit of
//! `F`, and only the subterms on the way.
//!
//! # Costs
//!
//! A candidate's cost is computed once, when it is found, and kept while the candidate stays.
//! That is right as long as costs only depend on the rule, the match and the formulas it uses
//! (true for [`RulesetCosts`](crate::RulesetCosts), and for
//! [`CompiledCosts`](crate::CompiledCosts), which supports the `taclet`, `app` and `formula`
//! stages).
//!
//! Costs that read the rest of the sequent or the proof history (the `sequent` and `history`
//! stages of the `\rulesets` expressions; [`CostModel::is_volatile`]) are not: the candidates
//! of such rules are kept apart from the heap, and their costs are brought up to date on every
//! goal, before it chooses ([`Agenda::refresh`]). The choice is the least current cost, the same
//! as from scratch.
//!
//! Bringing a cost up to date means computing it again if it reads the rest of the sequent
//! ([`CostModel::reads_sequent`]): any step may change that. A cost that only reads the history
//! reads the steps of the branch that apply the candidate's own rule (the guards
//! `no_duplicate_app` and its kin), so it is kept, with the candidate, until the branch applies
//! that rule again: the agenda marks the point of the branch it was last brought up to date at
//! ([`Mark`]), and computes again the costs of the candidates of the rules applied since.
//!
//! Such a cost can be expensive: whether to multiply two inequations is a question to every formula
//! of the sequent, and there are many pairs. But most goals choose a cheap simplification anyway.
//! So if the model knows a cost that the candidates of a rule are never below
//! ([`CostModel::least_cost`]), their costs are *postponed* while the goal has a candidate that is
//! cheaper than that. This does not change the choice. (KeY's queue does the same: it asks about
//! an application when it gets to the front.)
//!
//! A cost that only reads the history reads it to veto, and the branch only grows: once the cost
//! is `top`, it stays `top`, and is not computed again.
//!
//! A volatile cost that only reads the history to veto (a guard such as `no_duplicate_app`) can be
//! `top` whatever the history ([`CostModel::always_top`]): such a candidate is dropped when it is
//! found, as one of a rule that is not volatile would be.
//!
//! The matches of rules with free schema variables are kept apart too, with their cost (which
//! only decides whether they are kept): they are the bases for instances
//! ([`Agenda::open_bases`], [`CostModel::instances`]), which the prover computes on every goal.
//!
//! # Offered instances
//!
//! The instances are computed anew on every goal, but their age is not: the agenda remembers,
//! for every instance offered on its branch, the depth of the goal it was first offered on
//! ([`Offered`]), and that depth is the instance's birth. An instance that is passed over thus
//! keeps its age while it waits, as a KeY container of an instance keeps the goal time it was
//! made at, and wins once the branch has grown by the difference in cost. A child inherits its
//! parent's record, without the instances whose find formula the step removed: a formula that
//! comes back is new (as in KeY, where it is a new sequent formula), and so are its instances.
//!
//! [`rebuild::all_candidates`]: crate::rebuild::all_candidates

use std::cmp::Ordering;
use std::collections::BinaryHeap;
use std::ops::ControlFlow;
use std::sync::Arc;

use dale_logic::{
    AssumesRef, Bindings, Find, NewFormulas, PatNode, PosInOccurrence, PosInTerm, Rule, RuleId,
    Sequent, Side, SubtermWalk, SvId, TermIdx, match_assumes, match_no_find, match_no_find_at,
    match_sequent_at, match_sequent_find_at,
};
use smallvec::SmallVec;

use crate::cache::{MatchCache, req_bit};
use crate::candidate::{Candidate, Env, side_ix};
use crate::cost::{Cost, CostCtx, CostModel};
use crate::hash::{FxMap, FxSet};
use crate::history::{FindAt, History, Mark};

type Formula = (Side, TermIdx);

/// Where a formula is in the order of the tie-break: (in the succedent, label).
type Place = (bool, u64);

/// The distance between the labels of formulas that are laid out afresh, and between appended
/// ones.
const GAP: u64 = 1 << 32;

#[derive(Clone, Copy, Debug)]
struct Meta {
    /// The depth of the node where the formula entered the sequent.
    birth: u32,
    label: u64,
}

/// A term find: the formula, and the position of the matched term in it.
type TermFind = (Side, TermIdx, PosInTerm);

#[derive(Debug)]
struct Cand {
    rule: RuleId,
    find: Option<TermFind>,
    /// The formulas of [`Bindings::matched`], in order.
    matched: SmallVec<[Formula; 2]>,
    /// The positions in [`Bindings::matched`] are those of the goal the candidate was found in.
    bindings: Arc<Bindings>,
    /// The cost, if the rule is not volatile ([`CostModel::is_volatile`]); otherwise it is
    /// computed on every goal, and this is 0.
    cost: Cost,
    birth: u32,
    key: Cost,
    volatile: bool,
    /// The rule has free schema variables: the candidate is a base for instances
    /// ([`Agenda::open_bases`]), never applied itself.
    open: bool,
    find_place: Option<Place>,
    matched_places: SmallVec<[Place; 2]>,
}

impl Cand {
    /// [`Candidate::cmp_key`], with labels for positions.
    fn cmp_order(&self, o: &Cand) -> Ordering {
        self.key
            .cmp(&o.key)
            .then(self.rule.cmp(&o.rule))
            .then_with(|| match (&self.find, &o.find) {
                (Some(a), Some(b)) => self
                    .find_place
                    .cmp(&o.find_place)
                    .then_with(|| a.2.as_slice().cmp(b.2.as_slice())),
                (a, b) => a.is_some().cmp(&b.is_some()),
            })
            .then_with(|| self.matched_places.cmp(&o.matched_places))
    }
}

/// A match of the find of a rule with `\assumes`, waiting to be completed by new formulas.
#[derive(Debug)]
struct FindMatch {
    rule: RuleId,
    find: Option<TermFind>,
    /// The formulas of a sequent find (the start of [`Bindings::matched`]).
    parts: SmallVec<[Formula; 2]>,
    bindings: Arc<Bindings>,
    /// The latest birth of the find formulas.
    birth: u32,
    find_place: Option<Place>,
    parts_places: SmallVec<[Place; 2]>,
}

#[derive(Clone, Copy, Debug)]
enum Item {
    Cand(u32),
    Find(u32),
}

#[derive(Clone, Debug)]
struct HeapItem {
    id: u32,
    cand: Arc<Cand>,
}

impl PartialEq for HeapItem {
    fn eq(&self, o: &Self) -> bool {
        self.cmp(o) == Ordering::Equal
    }
}
impl Eq for HeapItem {}
impl PartialOrd for HeapItem {
    fn partial_cmp(&self, o: &Self) -> Option<Ordering> {
        Some(self.cmp(o))
    }
}
impl Ord for HeapItem {
    /// Reversed: [`BinaryHeap`] puts the greatest on top.
    fn cmp(&self, o: &Self) -> Ordering {
        o.cand.cmp_order(&self.cand).then(o.id.cmp(&self.id))
    }
}

/// A candidate of a volatile rule (or of a rule with free schema variables) in the lists kept
/// apart from the heap.
#[derive(Clone, Copy, Debug)]
struct Vol {
    id: u32,
    /// For a volatile rule: its cost as of the agenda's [`mark`](Agenda::mark) (as
    /// [`Agenda::refresh`] left it); `None` if it has not been computed yet, or was postponed.
    cost: Option<Cost>,
}

/// What identifies a candidate: two matches of a rule that use the same formulas (and the same
/// term position) have the same bindings.
type Identity = (RuleId, Option<TermFind>, SmallVec<[Formula; 2]>);

/// What identifies an instance: the rule, where its `\find` is, and the terms of its free schema
/// variables. The bindings the match fixed follow from the find.
pub(crate) type OfferKey = (RuleId, FindAt, Box<[(SvId, TermIdx)]>);

/// The instances offered on a branch, with the depth of the goal each was first offered on (see
/// the module documentation), while the formulas of their find stay in the sequent: once one
/// leaves ([`forget`](Self::forget)), the instances found at it are forgotten, and if the
/// formula comes back, its instances are offered anew, as for any new formula.
#[derive(Clone, Debug, Default)]
pub(crate) struct Offered {
    /// By the formula of the find (the first one of a sequent find; `None` for a rule without
    /// find).
    by_find: FxMap<Option<Formula>, FxMap<OfferKey, u32>>,
    /// For the other formulas of sequent finds: the formulas whose entries have finds with them.
    also: FxMap<Formula, SmallVec<[Formula; 1]>>,
}

impl Offered {
    /// The depth at which the instance `key` was first offered, `depth` if this is the first time.
    pub(crate) fn birth(&mut self, key: OfferKey, depth: u32) -> u32 {
        let parts: SmallVec<[Formula; 2]> = match &key.1 {
            FindAt::None => SmallVec::new(),
            FindAt::Term(s, f, _) => smallvec::smallvec![(*s, *f)],
            FindAt::Formulas(fs) => fs.iter().copied().collect(),
        };
        let group = self.by_find.entry(parts.first().copied()).or_default();
        let len = group.len();
        let birth = *group.entry(key).or_insert(depth);
        if group.len() > len {
            for &p in parts.iter().skip(1) {
                let a = self.also.entry(p).or_default();
                if !a.contains(&parts[0]) {
                    a.push(parts[0]);
                }
            }
        }
        birth
    }

    /// Forgets the instances whose find uses one of the formulas `left`, which left the sequent.
    pub(crate) fn forget(&mut self, left: impl IntoIterator<Item = Formula>) {
        for f in left {
            self.by_find.remove(&Some(f));
            for h in self.also.remove(&f).unwrap_or_default() {
                if let Some(group) = self.by_find.get_mut(&Some(h)) {
                    group.retain(|k, _| !matches!(&k.1, FindAt::Formulas(fs) if fs.contains(&f)));
                }
            }
        }
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.by_find.is_empty()
    }
}

/// The candidates of one goal: every match of an automatic rule in its sequent whose cost is not
/// [`Cost::TOP`], each once. See the module documentation.
#[derive(Debug, Default)]
pub struct Agenda {
    /// Per side (`[antecedent, succedent]`) and position.
    meta: [Vec<Meta>; 2],
    /// By id; `None` once dropped.
    cands: Vec<Option<Arc<Cand>>>,
    /// The candidates of rules that are not volatile, least on top; dropped ones are skipped
    /// when they reach the top.
    heap: BinaryHeap<HeapItem>,
    /// The candidates of volatile rules (also dropped ones, until compacted, copied or
    /// refreshed).
    volatile: Vec<Vol>,
    /// The candidates of rules with free schema variables, in the order they were found (also
    /// dropped ones, until compacted, copied or refreshed).
    open: Vec<Vol>,
    /// The point of the branch that the costs of the volatile candidates are up to date with,
    /// as far as they read the history.
    mark: Mark,
    finds: Vec<Option<Arc<FindMatch>>>,
    /// The candidates and find matches that use a formula (also dropped ones, until compacted).
    by_formula: FxMap<Formula, SmallVec<[Item; 4]>>,
    /// The find matches whose `\assumes` pattern (the second number) can only match that formula.
    waiting: FxMap<Formula, SmallVec<[(u32, u32); 2]>>,
    /// The other find matches, by rule and `\assumes` pattern.
    dormant: FxMap<(RuleId, u32), Vec<u32>>,
    live_cands: usize,
    live_finds: usize,
    /// The instances offered on the goal's branch.
    pub(crate) offered: Offered,
}

/// Buffers for changing agendas, kept by the worker (in its [`MatchCache`]) so that a change
/// does not allocate them anew.
#[derive(Default)]
pub(crate) struct Bufs {
    out: Vec<RuleId>,
    refs: Vec<AssumesRef>,
    walk: SubtermWalk,
    /// Identities of the candidates found through a focused match in this change: a match that
    /// uses two new formulas is found for each of them.
    seen: FxSet<Identity>,
    /// The same for find matches of rules whose find has two parts.
    seen_finds: FxSet<(RuleId, SmallVec<[Formula; 2]>)>,
    /// Per side and position: the formula is new in this change.
    is_new: [Vec<bool>; 2],
}

impl Clone for Agenda {
    /// A copy for a sibling goal, with room to grow: the copy gets new candidates right away, and
    /// growing a vector from its exact size would copy it again.
    fn clone(&self) -> Self {
        fn roomy<T: Clone>(v: &[T]) -> Vec<T> {
            let mut out = Vec::with_capacity(v.len() + v.len() / 2 + 8);
            out.extend_from_slice(v);
            out
        }
        let mut heap = roomy(self.heap.as_slice());
        // dropped candidates are not worth copying
        heap.retain(|h| self.cands[h.id as usize].is_some());
        Agenda {
            meta: [roomy(&self.meta[0]), roomy(&self.meta[1])],
            cands: roomy(&self.cands),
            heap: BinaryHeap::from(heap),
            volatile: self
                .volatile
                .iter()
                .copied()
                .filter(|v| self.cands[v.id as usize].is_some())
                .collect(),
            open: self
                .open
                .iter()
                .copied()
                .filter(|v| self.cands[v.id as usize].is_some())
                .collect(),
            mark: self.mark.clone(),
            finds: roomy(&self.finds),
            by_formula: self.by_formula.clone(),
            waiting: self.waiting.clone(),
            dormant: self.dormant.clone(),
            live_cands: self.live_cands,
            live_finds: self.live_finds,
            offered: self.offered.clone(),
        }
    }
}

/// Buffers for [`Agenda::child`].
#[derive(Default)]
pub(crate) struct ChildBufs {
    labels: Vec<Option<Meta>>,
    removed: Vec<Formula>,
    fresh_at: [Vec<usize>; 2],
    meta: [Vec<Meta>; 2],
}

/// The state of one change of an agenda.
struct Build<'a, 'e, C> {
    env: &'a Env<'e, C>,
    cache: &'a mut MatchCache,
    seq: &'a Sequent,
    bufs: Bufs,
}

impl<'a, 'e, C> Build<'a, 'e, C> {
    fn new(env: &'a Env<'e, C>, cache: &'a mut MatchCache, seq: &'a Sequent) -> Self {
        let mut bufs = std::mem::take(&mut cache.bufs);
        bufs.seen.clear();
        bufs.seen_finds.clear();
        Build {
            env,
            cache,
            seq,
            bufs,
        }
    }

    fn finish(self) {
        self.cache.bufs = self.bufs;
    }
}

impl<'a, 'e, C: CostModel> Build<'a, 'e, C> {
    fn take(&mut self, r: RuleId) -> Bindings {
        self.cache.take(self.env.rules, r)
    }

    fn put(&mut self, r: RuleId, b: Bindings) {
        self.cache.put(r, b);
    }
}

impl Agenda {
    /// The agenda of a goal with nothing to start from (the root): every formula is matched.
    pub(crate) fn for_goal<C: CostModel>(
        env: &Env<'_, C>,
        cache: &mut MatchCache,
        seq: &Sequent,
    ) -> Agenda {
        let births = [Side::Antecedent, Side::Succedent].map(|s| vec![0; seq.semisequent(s).len()]);
        Self::build(env, cache, seq, &births)
    }

    /// Builds the agenda of `seq` from scratch, with the given births and fresh labels.
    fn build<C: CostModel>(
        env: &Env<'_, C>,
        cache: &mut MatchCache,
        seq: &Sequent,
        births: &[Vec<u32>; 2],
    ) -> Agenda {
        let mut ag = Agenda {
            meta: [0, 1].map(|k| {
                births[k]
                    .iter()
                    .enumerate()
                    .map(|(i, &birth)| Meta {
                        birth,
                        label: (i as u64 + 1) * GAP,
                    })
                    .collect()
            }),
            ..Agenda::default()
        };
        let new = [Side::Antecedent, Side::Succedent]
            .map(|s| (0..seq.semisequent(s).len()).collect::<Vec<_>>());
        ag.ingest(env, cache, seq, &new, false);
        // rules without find and `\assumes` apply to every goal and use no formula: found once at
        // the root (or a rebuild), they stay
        for &r in env.index.no_find_plain() {
            let rule = &env.rules[r as usize];
            let mut b = cache.take(env.rules, r);
            let mut found: SmallVec<[Bindings; 1]> = SmallVec::new();
            let _ = match_no_find(env.pool, rule, seq, &mut b, &mut |m| {
                found.push(m.clone());
                ControlFlow::Continue(())
            });
            cache.put(r, b);
            let mut bx = Build::new(env, cache, seq);
            for m in found {
                ag.add_cand(
                    &mut bx,
                    r,
                    None,
                    SmallVec::new(),
                    Arc::new(m),
                    0,
                    None,
                    SmallVec::new(),
                    false,
                );
            }
            bx.finish();
        }
        ag
    }

    /// The agenda of a child of this agenda's goal `parent`, whose sequent is `child`. `new`
    /// gives the positions of the formulas the step put in (`None`: unknown, every formula not
    /// in the parent is new); they are born at `depth`.
    pub(crate) fn child<C: CostModel>(
        mut self,
        env: &Env<'_, C>,
        cache: &mut MatchCache,
        parent: &Sequent,
        child: &Sequent,
        new: Option<&[NewFormulas; 2]>,
        depth: u32,
    ) -> Agenda {
        let mut cb = std::mem::take(&mut cache.child_bufs);
        let ChildBufs {
            labels,
            removed,
            fresh_at,
            meta,
        } = &mut cb;
        removed.clear();
        let mut room = true;
        for side in [Side::Antecedent, Side::Succedent] {
            let k = side_ix(side);
            let (old, kid) = (
                parent.semisequent(side).as_slice(),
                child.semisequent(side).as_slice(),
            );
            let is_fresh = |i: usize| {
                new.is_some_and(|n| {
                    let i = i as u32;
                    n[k].inserted.contains(&i) || n[k].appended.contains(&i)
                })
            };
            // the old formulas a child keeps are a subsequence of the parent's: one pass finds
            // them and their labels; new ones get `None` for now
            labels.clear();
            fresh_at[k].clear();
            let mut j = 0;
            for (i, &f) in kid.iter().enumerate() {
                if !is_fresh(i) {
                    let start = j;
                    while j < old.len() && old[j] != f {
                        j += 1;
                    }
                    if j < old.len() {
                        removed.extend(old[start..j].iter().map(|&g| (side, g)));
                        labels.push(Some(self.meta[k][j]));
                        j += 1;
                        continue;
                    }
                    // not in the parent after all (only if `new` is unknown or wrong)
                    j = start;
                }
                labels.push(None);
                fresh_at[k].push(i);
            }
            // an old formula that is new again elsewhere on the side was removed too
            removed.extend(old[j..].iter().map(|&g| (side, g)));
            let out = &mut meta[k];
            out.clear();
            let mut i = 0;
            while i < labels.len() {
                if let Some(m) = labels[i] {
                    out.push(m);
                    i += 1;
                    continue;
                }
                let run = labels[i..].iter().take_while(|l| l.is_none()).count();
                let lo = out.last().map_or(0, |m: &Meta| m.label);
                let hi = labels.get(i + run).map(|l| l.unwrap().label);
                let n = run as u64;
                let step = match hi {
                    // appended: a fixed gap, as long as there is room
                    None if lo.checked_add(n.saturating_mul(GAP)).is_some() => GAP,
                    None => (u64::MAX - lo) / (n + 1),
                    Some(hi) => (hi - lo) / (n + 1),
                };
                if step == 0 {
                    room = false;
                }
                for r in 0..n {
                    out.push(Meta {
                        birth: depth,
                        label: lo.wrapping_add(step.wrapping_mul(r + 1)),
                    });
                }
                i += run;
            }
        }
        if !room {
            let births = [0, 1].map(|k| meta[k].iter().map(|m| m.birth).collect());
            cache.child_bufs = cb;
            let mut ag = Self::build(env, cache, child, &births);
            ag.offered = std::mem::take(&mut self.offered);
            return ag;
        }
        // the old metadata goes into the buffers, to be reused
        std::mem::swap(&mut self.meta, meta);
        for &f in removed.iter() {
            self.remove_formula(env.rules, f);
        }
        self.ingest(env, cache, child, fresh_at, true);
        cache.child_bufs = cb;
        if self.cands.len() > 2 * self.live_cands + 64
            || self.finds.len() > 2 * self.live_finds + 64
        {
            self.compact(env.rules);
        }
        self
    }

    /// Brings the costs of the volatile candidates up to date with the agenda's goal: its sequent
    /// `seq` and its history `hist` (see the module documentation). [`best`](Self::best),
    /// [`candidates`](Self::candidates) and [`open_bases`](Self::open_bases) read them.
    /// Unless `all`, the costs that cannot matter for `best` are postponed, and `candidates` must
    /// not be called.
    pub(crate) fn refresh<C: CostModel>(
        &mut self,
        env: &Env<'_, C>,
        seq: &Sequent,
        hist: &History,
        all: bool,
    ) {
        let mut applied: SmallVec<[RuleId; 4]> = SmallVec::new();
        let unknown = !hist.rules_since(&self.mark, |r| {
            if !applied.contains(&r) {
                applied.push(r);
            }
        });
        self.mark = hist.mark();
        let mut least = self.heap_top().map(|top| top.cand.key);
        let cands = &self.cands;
        let due = |v: &Vol, c: &Cand| {
            if !c.volatile {
                return false;
            }
            if env.costs.reads_sequent(c.rule) {
                return true;
            }
            // the history only grows, and only vetoes: `top` stays `top` on the branch
            unknown
                || v.cost
                    .is_none_or(|x| !x.is_top() && applied.contains(&c.rule))
        };
        // dropped ones go on the way
        self.open.retain(|v| cands[v.id as usize].is_some());
        self.volatile.retain(|v| cands[v.id as usize].is_some());
        for v in &mut self.open {
            let c = cands[v.id as usize].as_ref().unwrap();
            if due(v, c) {
                v.cost = Some(volatile_cost(env, c, seq, hist));
            }
        }
        // those with a known least cost wait until the others have their costs
        let mut waiting: Vec<(usize, Cost)> = Vec::new();
        for (i, v) in self.volatile.iter_mut().enumerate() {
            let c = cands[v.id as usize].as_ref().unwrap();
            if due(v, c) {
                if !all && let Some(bound) = env.costs.least_cost(c.rule) {
                    v.cost = None;
                    waiting.push((i, bound + age(env, c.birth)));
                    continue;
                }
                v.cost = Some(volatile_cost(env, c, seq, hist));
            }
            lower(&mut least, v, env, c);
        }
        for (i, bound) in waiting {
            // on a tie, the candidates are compared further: only a greater key is out
            if least.is_some_and(|l| bound > l) {
                continue;
            }
            let v = &mut self.volatile[i];
            let c = cands[v.id as usize].as_ref().unwrap();
            v.cost = Some(volatile_cost(env, c, seq, hist));
            lower(&mut least, v, env, c);
        }
    }

    /// The least candidate of the rules that are not volatile.
    fn heap_top(&mut self) -> Option<&HeapItem> {
        while let Some(top) = self.heap.peek() {
            if self.cands[top.id as usize].is_some() {
                break;
            }
            self.heap.pop();
        }
        self.heap.peek()
    }

    /// The candidate to apply, the least by [`Candidate::cmp_key`], with positions in `seq`, the
    /// sequent of the agenda's goal, and the costs of volatile rules as of the last
    /// [`refresh`](Self::refresh). It stays in the agenda.
    pub(crate) fn best<C: CostModel>(
        &mut self,
        env: &Env<'_, C>,
        seq: &Sequent,
    ) -> Option<Candidate> {
        let mut best = self.heap_top().map(|top| resolve(&top.cand, seq));
        for v in &self.volatile {
            let Some(c) = &self.cands[v.id as usize] else {
                continue;
            };
            // postponed: not the least
            let Some(cost) = v.cost.filter(|c| !c.is_top()) else {
                continue;
            };
            let key = cost + age(env, c.birth);
            // the cheap test first: candidates are compared by key first
            if best.as_ref().is_some_and(|b| key > b.key) {
                continue;
            }
            let x = with_cost(resolve(c, seq), cost, key);
            if best
                .as_ref()
                .is_none_or(|b: &Candidate| x.cmp_key(b) == Ordering::Less)
            {
                best = Some(x);
            }
        }
        best
    }

    /// All candidates whose cost is not [`Cost::TOP`] in this goal, with positions in `seq`
    /// (the sequent of the agenda's goal), in no particular order.
    pub(crate) fn candidates<C: CostModel>(
        &self,
        env: &Env<'_, C>,
        seq: &Sequent,
    ) -> Vec<Candidate> {
        let mut out: Vec<Candidate> = self
            .cands
            .iter()
            .flatten()
            .filter(|c| !c.open && !c.volatile)
            .map(|c| resolve(c, seq))
            .collect();
        out.extend(
            self.volatile
                .iter()
                .filter_map(|v| self.current(env, v, seq)),
        );
        out
    }

    /// The candidate `v` of the lists kept apart from the heap, with positions in `seq` and its
    /// cost as of the last [`refresh`](Self::refresh); `None` if it was dropped or its cost is
    /// [`Cost::TOP`].
    fn current<C: CostModel>(&self, env: &Env<'_, C>, v: &Vol, seq: &Sequent) -> Option<Candidate> {
        let c = self.cands[v.id as usize].as_ref()?;
        if !c.volatile {
            return Some(resolve(c, seq));
        }
        let cost = refreshed(v)?;
        Some(with_cost(resolve(c, seq), cost, cost + age(env, c.birth)))
    }

    /// The matches of rules with free schema variables whose cost (with those unbound) is not
    /// [`Cost::TOP`] in this goal, with positions in `seq`: the bases for instances
    /// ([`CostModel::instances`]), in the order they were found.
    pub(crate) fn open_bases<C: CostModel>(
        &self,
        env: &Env<'_, C>,
        seq: &Sequent,
    ) -> Vec<Candidate> {
        self.open
            .iter()
            .filter_map(|v| self.current(env, v, seq))
            .collect()
    }

    /// The number of candidates.
    pub fn len(&self) -> usize {
        self.live_cands
    }

    pub fn is_empty(&self) -> bool {
        self.live_cands == 0
    }

    /// Per side and position, the depth at which the formula entered the sequent.
    pub fn births(&self) -> [Vec<u32>; 2] {
        [0, 1].map(|k| self.meta[k].iter().map(|m| m.birth).collect())
    }

    fn remove_formula(&mut self, rules: &[Rule], f: Formula) {
        let Some(items) = self.by_formula.remove(&f) else {
            return;
        };
        for it in items {
            match it {
                Item::Cand(id) => {
                    if self.cands[id as usize].take().is_some() {
                        self.live_cands -= 1;
                    }
                }
                Item::Find(id) => {
                    if let Some(fm) = self.finds[id as usize].take() {
                        self.live_finds -= 1;
                        // off the waiting lists too (they are keyed by the formula waited for,
                        // and would fill up with dropped find matches); the dormant lists are
                        // cleaned when compacting
                        let rule = &rules[fm.rule as usize];
                        for (j, a) in rule.assumes().iter().enumerate() {
                            if let Some(t) = determined(rule, &fm.bindings, j)
                                && let Some(w) = self.waiting.get_mut(&(a.side, t))
                            {
                                w.retain(|&mut (x, _)| x != id);
                                if w.is_empty() {
                                    self.waiting.remove(&(a.side, t));
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    /// Adds the candidates that use one of the formulas at the positions `new` of `seq` (and
    /// with `wake`, those that complete an older find match).
    fn ingest<C: CostModel>(
        &mut self,
        env: &Env<'_, C>,
        cache: &mut MatchCache,
        seq: &Sequent,
        new: &[Vec<usize>; 2],
        wake: bool,
    ) {
        let mut bx = Build::new(env, cache, seq);
        let first_find = self.finds.len() as u32;
        for side in [Side::Antecedent, Side::Succedent] {
            for &i in &new[side_ix(side)] {
                let f = seq.semisequent(side).as_slice()[i];
                self.sequent_finds(&mut bx, side, i, f);
                self.term_finds(&mut bx, side, i, f);
                self.no_finds(&mut bx, side, i, f);
            }
        }
        if !wake {
            bx.finish();
            return;
        }
        let mut refs = std::mem::take(&mut bx.bufs.refs);
        for side in [Side::Antecedent, Side::Succedent] {
            for &i in &new[side_ix(side)] {
                let f = seq.semisequent(side).as_slice()[i];
                let mut woken: SmallVec<[(u32, u32); 4]> = SmallVec::new();
                if let Some(w) = self.waiting.get(&(side, f)) {
                    woken.extend(w.iter().copied());
                }
                env.index
                    .find_assumes_candidates(env.pool, side, f, &mut refs);
                for &(r, j) in &refs {
                    if let Some(d) = self.dormant.get(&(r, j)) {
                        woken.extend(d.iter().map(|&id| (id, j)));
                    }
                }
                for (id, j) in woken {
                    // find matches of this change were completed with every formula already
                    if id >= first_find {
                        continue;
                    }
                    if let Some(fm) = self.finds[id as usize].clone() {
                        self.complete(&mut bx, &fm, Some((j as usize, i)));
                    }
                }
            }
        }
        bx.bufs.refs = refs;
        self.wake_keyed(&mut bx, new);
        bx.finish();
    }

    /// Completes the keyed term-find matches ([`TermMatch::keyed`]) of the old formulas with the
    /// new formulas at the positions `new`: per new formula, the old formulas whose `req` summary
    /// may contain it are walked, down the subterms whose summaries may contain it.
    fn wake_keyed<C: CostModel>(&mut self, bx: &mut Build<'_, '_, C>, new: &[Vec<usize>; 2]) {
        let env = bx.env;
        let seq = bx.seq;
        let mut is_new = std::mem::take(&mut bx.bufs.is_new);
        for side in [Side::Antecedent, Side::Succedent] {
            let k = side_ix(side);
            is_new[k].clear();
            is_new[k].resize(seq.semisequent(side).len(), false);
            for &i in &new[k] {
                is_new[k][i] = true;
            }
        }
        let mut walk = std::mem::take(&mut bx.bufs.walk);
        for fside in [Side::Antecedent, Side::Succedent] {
            for &fi in &new[side_ix(fside)] {
                let f = seq.semisequent(fside).as_slice()[fi];
                let bit = req_bit(f);
                for gside in [Side::Antecedent, Side::Succedent] {
                    for (gi, &g) in seq.semisequent(gside).as_slice().iter().enumerate() {
                        if is_new[side_ix(gside)][gi]
                            || bx.cache.req(env.pool, env.rules, env.index, g) & bit == 0
                        {
                            continue;
                        }
                        let place = self.place(gside, gi);
                        let birth = self.birth(gside, gi);
                        walk.walk(env.pool, g, |t, path| {
                            if bx.cache.req(env.pool, env.rules, env.index, t) & bit == 0 {
                                return false;
                            }
                            let (range, _) = bx.cache.get_range(env.pool, env.rules, env.index, t);
                            for k in range {
                                let tm = bx.cache.matches(k);
                                if !tm.keyed {
                                    continue;
                                }
                                let rule = &env.rules[tm.rule as usize];
                                for (j, a) in rule.assumes().iter().enumerate() {
                                    if a.side != fside
                                        || determined(rule, &tm.bindings, j) != Some(f)
                                        || !keyed_ready(rule, &tm.bindings, seq, Some(j))
                                    {
                                        continue;
                                    }
                                    let fm = FindMatch {
                                        rule: tm.rule,
                                        find: Some((gside, g, path.clone())),
                                        parts: SmallVec::new(),
                                        bindings: tm.bindings.clone(),
                                        birth,
                                        find_place: Some(place),
                                        parts_places: SmallVec::new(),
                                    };
                                    self.complete(bx, &fm, Some((j, fi)));
                                    // `tm` borrowed the cache, which `complete` may use
                                    break;
                                }
                            }
                            true
                        });
                    }
                }
            }
        }
        bx.bufs.walk = walk;
        bx.bufs.is_new = is_new;
    }

    fn sequent_finds<C: CostModel>(
        &mut self,
        bx: &mut Build<'_, '_, C>,
        side: Side,
        i: usize,
        f: TermIdx,
    ) {
        let env = bx.env;
        let mut rules = std::mem::take(&mut bx.bufs.out);
        env.index.sequent_candidates(env.pool, side, f, &mut rules);
        for &r in &rules {
            let rule = &env.rules[r as usize];
            let two_parts = matches!(
                rule.find(),
                Find::Sequent {
                    ante: Some(_),
                    succ: Some(_)
                }
            );
            // a rule without `\assumes` is matched completely (with its conditions) right away
            let complete = rule.assumes().is_empty();
            let mut b = bx.take(r);
            let mut found: SmallVec<[Bindings; 1]> = SmallVec::new();
            let mut k = |m: &Bindings| {
                found.push(m.clone());
                ControlFlow::Continue(())
            };
            let _ = if complete {
                match_sequent_at(env.pool, rule, bx.seq, side, i, &mut b, &mut k)
            } else {
                match_sequent_find_at(env.pool, rule, bx.seq, side, i, &mut b, &mut k)
            };
            bx.put(r, b);
            for m in found {
                let parts: SmallVec<[Formula; 2]> = m
                    .matched()
                    .iter()
                    .map(|&(s, ix)| (s, bx.seq.semisequent(s).as_slice()[ix as usize]))
                    .collect();
                if two_parts && !bx.bufs.seen_finds.insert((r, parts.clone())) {
                    continue;
                }
                let places: SmallVec<[Place; 2]> = m
                    .matched()
                    .iter()
                    .map(|&(s, ix)| self.place(s, ix as usize))
                    .collect();
                let birth = m
                    .matched()
                    .iter()
                    .map(|&(s, ix)| self.birth(s, ix as usize))
                    .max()
                    .unwrap_or(0);
                if complete {
                    self.add_cand(bx, r, None, parts, Arc::new(m), birth, None, places, false);
                    continue;
                }
                self.add_find(
                    bx,
                    FindMatch {
                        rule: r,
                        find: None,
                        parts,
                        bindings: Arc::new(m),
                        birth,
                        find_place: None,
                        parts_places: places,
                    },
                );
            }
        }
        bx.bufs.out = rules;
    }

    fn term_finds<C: CostModel>(
        &mut self,
        bx: &mut Build<'_, '_, C>,
        side: Side,
        i: usize,
        f: TermIdx,
    ) {
        let env = bx.env;
        let place = self.place(side, i);
        let birth = self.birth(side, i);
        let mut walk = std::mem::take(&mut bx.bufs.walk);
        walk.walk(env.pool, f, |t, path| {
            let (range, any) = bx.cache.get_range(env.pool, env.rules, env.index, t);
            for k in range {
                let tm = bx.cache.matches(k);
                // a keyed match is not kept; it is completed here if its `\assumes` formulas are
                // there, and found again through the cache's `req` when they come in
                if tm.keyed
                    && !keyed_ready(&env.rules[tm.rule as usize], &tm.bindings, bx.seq, None)
                {
                    continue;
                }
                let tm = tm.clone();
                let find = Some((side, f, path.clone()));
                if tm.complete {
                    self.add_cand(
                        bx,
                        tm.rule,
                        find,
                        SmallVec::new(),
                        tm.bindings,
                        birth,
                        Some(place),
                        SmallVec::new(),
                        false,
                    );
                } else {
                    let fm = FindMatch {
                        rule: tm.rule,
                        find,
                        parts: SmallVec::new(),
                        bindings: tm.bindings,
                        birth,
                        find_place: Some(place),
                        parts_places: SmallVec::new(),
                    };
                    if tm.keyed {
                        self.complete(bx, &fm, None);
                    } else {
                        self.add_find(bx, fm);
                    }
                }
            }
            any
        });
        bx.bufs.walk = walk;
    }

    fn no_finds<C: CostModel>(
        &mut self,
        bx: &mut Build<'_, '_, C>,
        side: Side,
        i: usize,
        f: TermIdx,
    ) {
        let env = bx.env;
        let mut refs = std::mem::take(&mut bx.bufs.refs);
        env.index.assumes_candidates(env.pool, side, f, &mut refs);
        for &(r, j) in &refs {
            let rule = &env.rules[r as usize];
            let mut b = bx.take(r);
            let mut found: SmallVec<[Bindings; 1]> = SmallVec::new();
            let _ = match_no_find_at(env.pool, rule, bx.seq, j as usize, i, &mut b, &mut |m| {
                found.push(m.clone());
                ControlFlow::Continue(())
            });
            bx.put(r, b);
            for m in found {
                let (matched, places, birth) = self.formulas_of(bx.seq, &m, 0);
                self.add_cand(bx, r, None, matched, Arc::new(m), birth, None, places, true);
            }
        }
        bx.bufs.refs = refs;
    }

    /// Records a find match (if its rule has `\assumes`) and adds its completions in the current
    /// sequent.
    fn add_find<C: CostModel>(&mut self, bx: &mut Build<'_, '_, C>, fm: FindMatch) {
        let rule = &bx.env.rules[fm.rule as usize];
        let fm = Arc::new(fm);
        if !rule.assumes().is_empty() {
            let id = self.finds.len() as u32;
            self.finds.push(Some(fm.clone()));
            self.live_finds += 1;
            self.index_find(rule, id, &fm);
        }
        self.complete(bx, &fm, None);
    }

    fn index_find(&mut self, rule: &Rule, id: u32, fm: &FindMatch) {
        if let Some((s, f, _)) = fm.find {
            self.by_formula
                .entry((s, f))
                .or_default()
                .push(Item::Find(id));
        }
        for &p in &fm.parts {
            self.by_formula.entry(p).or_default().push(Item::Find(id));
        }
        for (j, a) in rule.assumes().iter().enumerate() {
            match determined(rule, &fm.bindings, j) {
                Some(t) => self
                    .waiting
                    .entry((a.side, t))
                    .or_default()
                    .push((id, j as u32)),
                None => self
                    .dormant
                    .entry((fm.rule, j as u32))
                    .or_default()
                    .push(id),
            }
        }
    }

    /// Adds the complete matches of a find match in the current sequent; with `focus`, only those
    /// in which the given `\assumes` pattern matches the given (new) formula first.
    fn complete<C: CostModel>(
        &mut self,
        bx: &mut Build<'_, '_, C>,
        fm: &FindMatch,
        focus: Option<(usize, usize)>,
    ) {
        let env = bx.env;
        let rule = &env.rules[fm.rule as usize];
        // a pattern that can only match one formula that is not there: no match (the common case
        // for `close`, whose find matches every formula of its side)
        for (j, a) in rule.assumes().iter().enumerate() {
            if focus.is_some_and(|(fj, _)| fj == j) {
                continue;
            }
            if let Some(t) = determined(rule, &fm.bindings, j)
                && !bx.seq.semisequent(a.side).contains(t)
            {
                return;
            }
        }
        let mut b = (*fm.bindings).clone();
        // the find formulas at their positions in this sequent
        for (k, &(s, f)) in fm.parts.iter().enumerate() {
            b.set_matched_index(k, index_of(bx.seq, s, f) as u32);
        }
        let mut found: SmallVec<[Bindings; 1]> = SmallVec::new();
        let _ = match_assumes(env.pool, rule, bx.seq, focus, &mut b, &mut |m| {
            found.push(m.clone());
            ControlFlow::Continue(())
        });
        for m in found {
            let n = fm.parts.len();
            let (rest, rest_places, birth) = self.formulas_of(bx.seq, &m, n);
            let mut matched = fm.parts.clone();
            matched.extend(rest);
            let mut places = fm.parts_places.clone();
            places.extend(rest_places);
            self.add_cand(
                bx,
                fm.rule,
                fm.find.clone(),
                matched,
                Arc::new(m),
                birth.max(fm.birth),
                fm.find_place,
                places,
                focus.is_some(),
            );
        }
    }

    /// The formulas of `m.matched()` from the `from`-th on (at positions of `seq`), their places
    /// and their latest birth.
    fn formulas_of(
        &self,
        seq: &Sequent,
        m: &Bindings,
        from: usize,
    ) -> (SmallVec<[Formula; 2]>, SmallVec<[Place; 2]>, u32) {
        let mut fs = SmallVec::new();
        let mut ps = SmallVec::new();
        let mut birth = 0;
        for &(s, ix) in &m.matched()[from..] {
            fs.push((s, seq.semisequent(s).as_slice()[ix as usize]));
            ps.push(self.place(s, ix as usize));
            birth = birth.max(self.birth(s, ix as usize));
        }
        (fs, ps, birth)
    }

    #[allow(clippy::too_many_arguments)]
    fn add_cand<C: CostModel>(
        &mut self,
        bx: &mut Build<'_, '_, C>,
        rule: RuleId,
        find: Option<TermFind>,
        matched: SmallVec<[Formula; 2]>,
        bindings: Arc<Bindings>,
        birth: u32,
        find_place: Option<Place>,
        matched_places: SmallVec<[Place; 2]>,
        dedup: bool,
    ) {
        let env = bx.env;
        let pos = find
            .as_ref()
            .map(|(s, f, p)| PosInOccurrence::new(*s, index_of(bx.seq, *s, *f), p.clone()));
        // the cost of a volatile rule's candidate is computed on every goal instead
        let volatile = env.costs.is_volatile(rule);
        let open = env.is_open(rule);
        let cx = CostCtx {
            pool: env.pool,
            rule_id: rule,
            rule: &env.rules[rule as usize],
            seq: bx.seq,
            find: pos.as_ref(),
            bindings: &bindings,
            hist: None,
        };
        let cost = if !volatile {
            env.costs.cost(&cx)
        } else if env.costs.always_top(&cx) {
            Cost::TOP
        } else {
            Cost::ZERO
        };
        if cost.is_top() {
            return;
        }
        if dedup && !bx.bufs.seen.insert((rule, find.clone(), matched.clone())) {
            return;
        }
        let key = cost + age(env, birth);
        let cand = Arc::new(Cand {
            rule,
            find,
            matched,
            bindings,
            cost,
            birth,
            key,
            volatile,
            open,
            find_place,
            matched_places,
        });
        let id = self.cands.len() as u32;
        self.index_cand(id, &cand);
        self.cands.push(Some(cand.clone()));
        if open {
            self.open.push(Vol { id, cost: None });
        } else if volatile {
            self.volatile.push(Vol { id, cost: None });
        } else {
            self.heap.push(HeapItem { id, cand });
        }
        self.live_cands += 1;
    }

    fn index_cand(&mut self, id: u32, c: &Cand) {
        if let Some((s, f, _)) = c.find {
            self.by_formula
                .entry((s, f))
                .or_default()
                .push(Item::Cand(id));
        }
        for &p in &c.matched {
            self.by_formula.entry(p).or_default().push(Item::Cand(id));
        }
    }

    /// Renumbers the candidates and find matches without the dropped ones.
    fn compact(&mut self, rules: &[Rule]) {
        // the costs of the volatile candidates, by old id
        let mut costs = vec![None; self.cands.len()];
        for v in self.volatile.iter().chain(&self.open) {
            costs[v.id as usize] = v.cost;
        }
        let cands: Vec<(Arc<Cand>, Option<Cost>)> = std::mem::take(&mut self.cands)
            .into_iter()
            .zip(costs)
            .filter_map(|(c, cost)| Some((c?, cost)))
            .collect();
        let finds: Vec<Arc<FindMatch>> = std::mem::take(&mut self.finds)
            .into_iter()
            .flatten()
            .collect();
        self.by_formula.clear();
        self.waiting.clear();
        self.dormant.clear();
        let mut heap = Vec::with_capacity(cands.len());
        self.volatile.clear();
        self.open.clear();
        for (id, (c, cost)) in cands.into_iter().enumerate() {
            self.index_cand(id as u32, &c);
            let v = Vol {
                id: id as u32,
                cost,
            };
            if c.open {
                self.open.push(v);
            } else if c.volatile {
                self.volatile.push(v);
            } else {
                heap.push(HeapItem {
                    id: id as u32,
                    cand: c.clone(),
                });
            }
            self.cands.push(Some(c));
        }
        self.heap = BinaryHeap::from(heap);
        for (id, fm) in finds.into_iter().enumerate() {
            self.index_find(&rules[fm.rule as usize], id as u32, &fm);
            self.finds.push(Some(fm));
        }
    }

    fn place(&self, side: Side, i: usize) -> Place {
        (side == Side::Succedent, self.meta[side_ix(side)][i].label)
    }

    fn birth(&self, side: Side, i: usize) -> u32 {
        self.meta[side_ix(side)][i].birth
    }
}

/// Whether every `\assumes` pattern of `rule` (but `skip`) can find its formula in `seq`; for
/// keyed matches, whose patterns are all determined.
fn keyed_ready(rule: &Rule, b: &Bindings, seq: &Sequent, skip: Option<usize>) -> bool {
    rule.assumes().iter().enumerate().all(|(j, a)| {
        Some(j) == skip
            || determined(rule, b, j).is_some_and(|t| seq.semisequent(a.side).contains(t))
    })
}

/// The formula an `\assumes` pattern can only match once the find matched: a ground pattern, or
/// a schema variable the find bound at the top level (`b` of `close`).
pub(crate) fn determined(rule: &Rule, b: &Bindings, j: usize) -> Option<TermIdx> {
    match rule.node(rule.assumes()[j].pat) {
        PatNode::Ground(g) => Some(*g),
        PatNode::Sv(sv) => match b.get_at_depth(*sv) {
            Some((t, 0)) => Some(t),
            _ => None,
        },
        PatNode::App { .. } => None,
    }
}

fn index_of(seq: &Sequent, side: Side, f: TermIdx) -> usize {
    seq.semisequent(side)
        .index_of(f)
        .expect("a candidate's formula is in its goal")
}

/// The age term of a candidate born at `birth`.
fn age<C>(env: &Env<'_, C>, birth: u32) -> Cost {
    Cost(env.age_weight.saturating_mul(birth as i64))
}

/// The cost of a candidate of a volatile rule in the goal with the sequent `seq` and the history
/// `hist`.
fn volatile_cost<C: CostModel>(env: &Env<'_, C>, c: &Cand, seq: &Sequent, hist: &History) -> Cost {
    let v = resolve(c, seq);
    env.costs.cost(&CostCtx {
        pool: env.pool,
        rule_id: v.rule,
        rule: &env.rules[v.rule as usize],
        seq,
        find: v.find.as_ref(),
        bindings: &v.bindings,
        hist: Some(hist),
    })
}

/// Lowers `least`, the least key so far, to that of the volatile candidate `c`, which `v` is of.
fn lower<C>(least: &mut Option<Cost>, v: &Vol, env: &Env<'_, C>, c: &Cand) {
    if let Some(cost) = v.cost.filter(|c| !c.is_top()) {
        let key = cost + age(env, c.birth);
        *least = Some(least.map_or(key, |l| l.min(key)));
    }
}

/// The cost of the volatile candidate `v` as of the last refresh, `None` if it is [`Cost::TOP`].
fn refreshed(v: &Vol) -> Option<Cost> {
    let cost = v.cost.expect("the agenda was refreshed for its goal");
    (!cost.is_top()).then_some(cost)
}

fn with_cost(mut c: Candidate, cost: Cost, key: Cost) -> Candidate {
    c.cost = cost;
    c.key = key;
    c
}

fn resolve(c: &Cand, seq: &Sequent) -> Candidate {
    let mut bindings = (*c.bindings).clone();
    for (k, &(s, f)) in c.matched.iter().enumerate() {
        bindings.set_matched_index(k, index_of(seq, s, f) as u32);
    }
    Candidate {
        rule: c.rule,
        find: c
            .find
            .as_ref()
            .map(|(s, f, p)| PosInOccurrence::new(*s, index_of(seq, *s, *f), p.clone())),
        bindings,
        cost: c.cost,
        birth: c.birth,
        key: c.key,
        instance: None,
    }
}
