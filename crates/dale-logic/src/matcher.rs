//! Matching rules against terms and sequents (the interpreter).
//!
//! Matching only reads the [`TermPool`]. A [`Bindings`] holds the instantiation of the schema
//! variables and generic slots; failed attempts are undone through a trail, so one `Bindings` can
//! be reused for all attempts.
//!
//! Semantics, following KeY where noted:
//! * a schema variable that occurs several times must match the same term; with hash-consed terms
//!   this is index equality, also modulo renaming of bound variables since de Bruijn indices are
//!   canonical;
//! * `\assumes` patterns are matched one after the other, each against *all* formulas of its
//!   side (depth-first with backtracking); one sequent formula may match several patterns (as in
//!   KeY);
//! * conditions are checked at the end;
//! * rules without `\find` ([`Find::None`]) only match their `\assumes` ([`match_no_find`],
//!   [`match_no_find_at`]);
//! * schema variables that are already bound when matching starts are constraints: they only
//!   match what they are bound to. That is how the free schema variables of a rule (those no
//!   pattern binds, [`Rule::free_svs`]) are supplied: [`Bindings::reset`], [`Bindings::set`], then
//!   match. Matching restores the bindings it started with.
//!
//! TODO: bucket the formulas of a semisequent by head operator; 97% of candidates fail in KeY's
//! profile. TODO: order the patterns statically (ground ones first, `\assumes` before a bare
//! schema variable `\find`).

use std::ops::ControlFlow;

use smallvec::SmallVec;

use crate::ids::SortIdx;
use crate::ids::TermIdx;
use crate::pattern::{Cond, Find, GenPat, MetaPat, PatId, PatNode, Rule, SortReq, SvId, SvKind};
use crate::pool::TermPool;
use crate::sequent::{Sequent, Side};
use crate::sig::{SortPat, binds_arg};

#[derive(Clone, Copy, Debug)]
enum Undo {
    Sv(u32),
    Slot(u32),
}

/// The instantiation found by a match.
///
/// Small rules fit inline, so that a strategy can keep many matches: copying one does not
/// allocate. (Strategies clone a `Bindings` for every match they keep.)
#[derive(Clone, Debug, Default)]
pub struct Bindings {
    /// For each schema variable: the matched term and the number of pattern binders above the
    /// place where it was first matched.
    svs: SmallVec<[Option<(TermIdx, u32)>; 4]>,
    slots: SmallVec<[Option<SortIdx>; 2]>,
    trail: SmallVec<[Undo; 4]>,
    /// The sequent formulas matched so far: the `\find` parts first, then the `\assumes`
    /// formulas, as (side, index in the semisequent).
    matched: SmallVec<[(Side, u32); 3]>,
}

impl Bindings {
    pub fn new(rule: &Rule) -> Self {
        let mut b = Self::default();
        b.reset(rule);
        b
    }

    /// Clears everything and sizes for `rule`.
    pub fn reset(&mut self, rule: &Rule) {
        self.svs.clear();
        self.svs.resize(rule.num_svs(), None);
        self.slots.clear();
        self.slots.resize(rule.num_slots(), None);
        self.trail.clear();
        self.matched.clear();
    }

    /// What the schema variable matched.
    pub fn get(&self, sv: SvId) -> Option<TermIdx> {
        self.svs[sv.0 as usize].map(|(t, _)| t)
    }

    /// What the schema variable matched and the number of pattern binders above the place where
    /// it matched first.
    pub fn get_at_depth(&self, sv: SvId) -> Option<(TermIdx, u32)> {
        self.svs[sv.0 as usize]
    }

    /// The sequent formulas the match used, as (side, index in the semisequent): first the formulas
    /// of a sequent `\find` (antecedent before succedent), then those of the `\assumes` patterns
    /// in order. Complete when the match callback is called.
    pub fn matched(&self) -> &[(Side, u32)] {
        &self.matched
    }

    /// Moves the `k`-th formula of [`matched`](Self::matched) to `index` of its side. A strategy
    /// that keeps a match while the sequent changes uses this to give [`apply_rule`] the
    /// positions in the current sequent (the formulas must be the same).
    ///
    /// [`apply_rule`]: crate::apply_rule
    pub fn set_matched_index(&mut self, k: usize, index: u32) {
        self.matched[k].1 = index;
    }

    /// Instantiates the Skolem schema variable `sv` with the closed term `t` (used by
    /// [`apply_rule_at`](crate::apply_rule_at) on its own copy of the bindings).
    pub(crate) fn put_skolem(&mut self, sv: SvId, t: TermIdx) {
        self.svs[sv.0 as usize] = Some((t, 0));
    }

    /// The generic argument bound to slot `i`.
    pub fn slot(&self, i: u32) -> Option<SortIdx> {
        self.slots[i as usize]
    }

    #[inline]
    fn mark(&self) -> usize {
        self.trail.len()
    }

    #[inline]
    fn undo(&mut self, mark: usize) {
        while self.trail.len() > mark {
            match self.trail.pop().unwrap() {
                Undo::Sv(i) => self.svs[i as usize] = None,
                Undo::Slot(i) => self.slots[i as usize] = None,
            }
        }
    }
}

/// Why [`Bindings::set`] refused a term.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SetError {
    UnknownSv(SvId),
    /// The term has loose bound variables; supplied terms must be closed.
    NotClosed,
    /// The term does not fit the schema variable (kind, sort, or the sort bound to its generic
    /// slot), or the schema variable is bound to a different term.
    Mismatch,
}

impl Bindings {
    /// Binds `sv` of `rule` to the closed term `t`, as if a pattern at the top level had matched
    /// it: the kind and sort are checked and a [`SortReq::Slot`] binds its slot. Meant for the
    /// free schema variables ([`Rule::free_svs`]); binding one that a pattern binds restricts the
    /// matches to those where it matches `t`. Binding the same term again is allowed.
    pub fn set(
        &mut self,
        pool: &TermPool,
        rule: &Rule,
        sv: SvId,
        t: TermIdx,
    ) -> Result<(), SetError> {
        if sv.0 as usize >= rule.num_svs() || self.svs.len() != rule.num_svs() {
            return Err(SetError::UnknownSv(sv));
        }
        if pool[t].loose() != 0 {
            return Err(SetError::NotClosed);
        }
        if bind_sv(pool, rule, self, sv, t, 0) && slot_bounds_hold(pool, rule, self) {
            Ok(())
        } else {
            Err(SetError::Mismatch)
        }
    }
}

/// A snapshot of the instantiation of a rule: what each schema variable and generic slot matched.
/// Kept in the proof tree for every rule application.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Instantiation {
    pub svs: Box<[Option<TermIdx>]>,
    pub slots: Box<[Option<SortIdx>]>,
}

impl Bindings {
    /// Copies the current bindings out.
    pub fn instantiation(&self) -> Instantiation {
        Instantiation {
            svs: self.svs.iter().map(|x| x.map(|(t, _)| t)).collect(),
            slots: self.slots.iter().copied().collect(),
        }
    }

    /// Whether the current bindings are `inst` (what [`instantiation`](Self::instantiation)
    /// would return), without copying them out.
    pub fn is_instantiation(&self, inst: &Instantiation) -> bool {
        self.svs.len() == inst.svs.len()
            && self.slots[..] == inst.slots[..]
            && self
                .svs
                .iter()
                .zip(&inst.svs)
                .all(|(a, b)| a.map(|(t, _)| t) == *b)
    }
}

/// `s == lift(t, k)` for the free variables of `t` (those at or above `cutoff` while descending
/// under binders), without building the lifted term.
fn is_lifted(pool: &TermPool, s: TermIdx, t: TermIdx, k: u32, cutoff: u32) -> bool {
    let tt = &pool[t];
    if tt.loose() <= cutoff {
        return s == t;
    }
    let st = &pool[s];
    let (to, so) = (&pool[tt.op()], &pool[st.op()]);
    if let Some(n) = to.var_index() {
        return so.var_index() == Some(n + k as u64) && st.sort() == tt.sort();
    }
    if to.decl() != so.decl() || tt.op() != st.op() {
        return false;
    }
    let bind = to.bind().map_or(0, |(m, _)| m);
    pool.subs_of(s)
        .iter()
        .zip(pool.subs_of(t))
        .enumerate()
        .all(|(i, (&sa, &ta))| {
            let c = if binds_arg(bind, i) {
                cutoff + 1
            } else {
                cutoff
            };
            is_lifted(pool, sa, ta, k, c)
        })
}

struct Ctx<'a> {
    pool: &'a TermPool,
    rule: &'a Rule,
    seq: &'a Sequent,
    /// `(a, i)`: the `\assumes` pattern `a` only matches the formula `i` of its side, and the
    /// patterns before `a` on that side do not match formula `i` (so that each match is found
    /// for exactly one `a`, see [`match_no_find_at`]).
    focus: Option<(usize, usize)>,
    /// Stop after the find: no `\assumes`, no conditions ([`match_term_find`]).
    find_only: bool,
}

impl Ctx<'_> {
    /// Matches pattern `p` against term `t` that sits below `depth` pattern binders.
    fn m(&self, b: &mut Bindings, p: PatId, t: TermIdx, depth: u32) -> bool {
        let pool = self.pool;
        match self.rule.node(p) {
            PatNode::Ground(g) => *g == t,
            PatNode::Sv(sv) => self.m_sv(b, *sv, t, depth),
            PatNode::App {
                decl,
                gens,
                meta,
                args,
                bind_mask,
            } => {
                let od = &pool[pool.op_of(t)];
                if od.decl() != *decl {
                    return false;
                }
                for (gp, ga) in gens.iter().zip(od.generics()) {
                    match gp {
                        GenPat::Exact(x) => {
                            if x != ga {
                                return false;
                            }
                        }
                        GenPat::Slot(i) => {
                            if !bind_slot(b, *i, *ga) {
                                return false;
                            }
                        }
                    }
                }
                for (mp, mv) in meta.iter().zip(od.meta()) {
                    if let MetaPat::Exact(x) = mp
                        && x != mv
                    {
                        return false;
                    }
                }
                let subs = pool.subs_of(t);
                for (i, (&a, &s)) in args.iter().zip(subs).enumerate() {
                    let d = depth + binds_arg(*bind_mask, i) as u32;
                    if !self.m(b, a, s, d) {
                        return false;
                    }
                }
                true
            }
        }
    }

    fn m_sv(&self, b: &mut Bindings, sv: SvId, t: TermIdx, depth: u32) -> bool {
        bind_sv(self.pool, self.rule, b, sv, t, depth)
    }

    fn conds_hold(&self, b: &Bindings) -> bool {
        self.rule.conds().iter().all(|c| match *c {
            Cond::NoFreeVar { sv, index } => match b.get(sv) {
                Some(t) => !self.pool[t].may_have_free(index),
                None => false,
            },
            Cond::NumberLiteral { sv } => b
                .get(sv)
                .is_some_and(|t| self.pool.digits_value(t).is_some()),
            Cond::SlotSubsort { .. } => true,
        }) && slot_bounds_hold(self.pool, self.rule, b)
            && self
                .rule
                .evals
                .iter()
                .all(|&t| crate::apply::tmpl_evaluable(self.pool, self.rule, b, t))
    }

    /// Matches the remaining find steps against sequent formulas, then the `\assumes` patterns,
    /// then checks the conditions.
    fn steps(
        &self,
        b: &mut Bindings,
        find: &[FindStep],
        assumes: usize,
        k: &mut dyn FnMut(&Bindings) -> ControlFlow<()>,
    ) -> ControlFlow<()> {
        if self.find_only && find.is_empty() {
            return k(b);
        }
        let mut skip = None;
        let (side, pat, at, rest_find, rest_assumes) = if let Some((f, r)) = find.split_first() {
            (f.side, f.pat, f.at, r, assumes)
        } else if let Some(a) = self.rule.assumes().get(assumes) {
            let at = match self.focus {
                Some((fa, fi)) if fa == assumes => Some(fi),
                Some((fa, fi)) if fa > assumes && self.rule.assumes()[fa].side == a.side => {
                    skip = Some(fi);
                    None
                }
                _ => None,
            };
            (a.side, a.pat, at, find, assumes + 1)
        } else {
            return if self.conds_hold(b) {
                k(b)
            } else {
                ControlFlow::Continue(())
            };
        };
        let formulas = self.seq.semisequent(side).as_slice();
        let range = match at {
            Some(i) => i..(i + 1).min(formulas.len()),
            None => 0..formulas.len(),
        };
        // A pattern that can only match one term (a ground pattern, or a schema variable that is
        // already bound at the top level, as `b` of `close` once its `\find` has matched) is
        // compared by index instead of being matched against every formula of the side.
        let only = match self.rule.node(pat) {
            PatNode::Ground(g) => Some(*g),
            PatNode::Sv(sv) => match b.svs[sv.0 as usize] {
                Some((t, 0)) => Some(t),
                _ => None,
            },
            PatNode::App { .. } => None,
        };
        for i in range {
            if skip == Some(i) {
                continue;
            }
            let f = formulas[i];
            if only.is_some_and(|t| t != f) {
                continue;
            }
            let mark = b.mark();
            b.matched.push((side, i as u32));
            let r = if self.m(b, pat, f, 0) {
                self.steps(b, rest_find, rest_assumes, k)
            } else {
                ControlFlow::Continue(())
            };
            b.matched.pop();
            b.undo(mark);
            r?;
        }
        ControlFlow::Continue(())
    }
}

/// A part of a sequent find: its pattern is matched against the formulas of `side`, or only
/// against the one at `at`.
#[derive(Clone, Copy)]
struct FindStep {
    side: Side,
    pat: PatId,
    at: Option<usize>,
}

/// Binds `sv` to `t` (below `depth` pattern binders), or checks that it is bound to the same term.
fn bind_sv(
    pool: &TermPool,
    rule: &Rule,
    b: &mut Bindings,
    sv: SvId,
    t: TermIdx,
    depth: u32,
) -> bool {
    if let Some((bound, d0)) = b.svs[sv.0 as usize] {
        if d0 == depth {
            return bound == t;
        }
        // A different binder depth: only terms that do not mention the pattern's own binders
        // can be the same, and they differ by the shift of the outer variables.
        let (bt, tt) = (&pool[bound], &pool[t]);
        if bt.may_have_free_below(d0) || tt.may_have_free_below(depth) {
            return false;
        }
        return if depth > d0 {
            is_lifted(pool, t, bound, depth - d0, 0)
        } else {
            is_lifted(pool, bound, t, d0 - depth, 0)
        };
    }
    let decl = rule.sv(sv);
    let sort = pool.sort_of(t);
    let is_formula = sort == pool.formula();
    match decl.kind {
        SvKind::Formula if !is_formula => return false,
        // a schema variable of a sort variable (`\sortVar`) also stands for formulas
        SvKind::Term if is_formula && !matches!(decl.sort, SortReq::Slot(_)) => return false,
        // made by `apply_rule_at`, never matched or supplied
        SvKind::Skolem { .. } => return false,
        _ => {}
    }
    match decl.sort {
        SortReq::Any => {}
        SortReq::Sub(s) => {
            if !pool.is_subsort(sort, s) {
                return false;
            }
        }
        SortReq::Slot(i) => {
            if !bind_slot(b, i, sort) {
                return false;
            }
        }
        // the slots bound before a mismatch are undone with the rest of the failed match
        SortReq::Pat(i) => {
            if !bind_sort_pat(pool, b, rule.sort_pat(i), sort) {
                return false;
            }
        }
    }
    b.svs[sv.0 as usize] = Some((t, depth));
    b.trail.push(Undo::Sv(sv.0));
    true
}

/// Matches the sort `v` against `p`, binding the slots of its [`SortPat::Param`]s.
fn bind_sort_pat(pool: &TermPool, b: &mut Bindings, p: &SortPat, v: SortIdx) -> bool {
    match p {
        SortPat::Param(i) => bind_slot(b, *i, v),
        SortPat::Inst { decl, args } => {
            let d = &pool[v];
            d.decl() == *decl
                && d.args().len() == args.len()
                && args
                    .iter()
                    .zip(d.args())
                    .all(|(p, &a)| bind_sort_pat(pool, b, p, a))
        }
    }
}

/// The [`Cond::SlotSubsort`]s of `rule` whose slots are all bound hold: the sort of the slot is
/// the bound or one of its subsorts. One with a slot not bound yet is checked once it is (a free
/// schema variable binds it with [`Bindings::set`]).
fn slot_bounds_hold(pool: &TermPool, rule: &Rule, b: &Bindings) -> bool {
    rule.conds().iter().all(|c| match *c {
        Cond::SlotSubsort { slot, bound } => match b.slot(slot) {
            Some(s) => below_pat(pool, b, s, rule.sort_pat(bound)).unwrap_or(true),
            None => true,
        },
        _ => true,
    })
}

/// Whether `s` is a subsort of (or equal to) the sort `p` stands for; `None` if `p` has a slot
/// that is not bound. The supersorts of `s` are interned with it, so `p` is compared with them
/// without making its sort.
fn below_pat(pool: &TermPool, b: &Bindings, s: SortIdx, p: &SortPat) -> Option<bool> {
    fn same(pool: &TermPool, b: &Bindings, x: SortIdx, p: &SortPat) -> Option<bool> {
        match p {
            SortPat::Param(i) => b.slot(*i).map(|y| x == y),
            SortPat::Inst { decl, args } => {
                let d = &pool[x];
                if d.decl() != *decl || d.args().len() != args.len() {
                    return Some(false);
                }
                let mut all = Some(true);
                for (&a, q) in d.args().iter().zip(args) {
                    match same(pool, b, a, q) {
                        Some(true) => {}
                        Some(false) => return Some(false),
                        None => all = None,
                    }
                }
                all
            }
        }
    }
    let mut res = Some(false);
    for x in std::iter::once(s)
        .chain(pool[s].ancestors().iter().copied())
        .chain(std::iter::once(pool.top()))
    {
        match same(pool, b, x, p) {
            Some(true) => return Some(true),
            Some(false) => {}
            None => res = None,
        }
    }
    res
}

fn bind_slot(b: &mut Bindings, i: u32, v: SortIdx) -> bool {
    match b.slots[i as usize] {
        Some(x) => x == v,
        None => {
            b.slots[i as usize] = Some(v);
            b.trail.push(Undo::Slot(i));
            true
        }
    }
}

/// Finds all matches of `rule` with its `\find` at the term `t` (for a [`Find::Term`] rule),
/// extended by matches of the `\assumes` formulas in `seq`. `k` is called for each complete match
/// (patterns and conditions); returning `Break` stops the search. The bindings are restored on
/// return, so `b` can be reused.
///
/// For rules with a [`Find::Sequent`] find use [`match_sequent`].
pub fn match_term(
    pool: &TermPool,
    rule: &Rule,
    seq: &Sequent,
    t: TermIdx,
    b: &mut Bindings,
    k: &mut dyn FnMut(&Bindings) -> ControlFlow<()>,
) -> ControlFlow<()> {
    term_steps(pool, rule, seq, t, false, b, k)
}

/// Only the `\find` part of [`match_term`]: `k` is called for each match of the find pattern at
/// `t`, before the `\assumes` patterns and the conditions, which [`match_assumes`] adds later.
/// A strategy uses this to keep the find matches of a formula while the rest of the sequent
/// changes. The match only depends on `t`.
pub fn match_term_find(
    pool: &TermPool,
    rule: &Rule,
    t: TermIdx,
    b: &mut Bindings,
    k: &mut dyn FnMut(&Bindings) -> ControlFlow<()>,
) -> ControlFlow<()> {
    // the sequent is not read before the `\assumes`
    let seq = Sequent::new();
    term_steps(pool, rule, &seq, t, true, b, k)
}

fn term_steps(
    pool: &TermPool,
    rule: &Rule,
    seq: &Sequent,
    t: TermIdx,
    find_only: bool,
    b: &mut Bindings,
    k: &mut dyn FnMut(&Bindings) -> ControlFlow<()>,
) -> ControlFlow<()> {
    let Find::Term(p) = rule.find() else {
        return ControlFlow::Continue(());
    };
    // A Skolem constant is closed: it cannot stand for something that depends on the variables
    // of binders around the find (that would need a Skolem function).
    if !rule.skolem_svs().is_empty() && !pool[t].is_closed() {
        return ControlFlow::Continue(());
    }
    let cx = Ctx {
        pool,
        rule,
        seq,
        focus: None,
        find_only,
    };
    let mark = b.mark();
    // what an `\add` uses must not mention binders around the find
    let added_closed = |b: &Bindings| {
        rule.added_svs()
            .iter()
            .all(|sv| match b.svs[sv.0 as usize] {
                Some((u, depth)) => pool[u].loose() <= depth,
                None => true,
            })
    };
    let r = if cx.m(b, p, t, 0) && (pool[t].is_closed() || added_closed(b)) {
        cx.steps(b, &[], 0, k)
    } else {
        ControlFlow::Continue(())
    };
    b.undo(mark);
    r
}

/// Like [`match_term`] for rules with a sequent `\find`: the find formulas range over the
/// formulas of their side.
pub fn match_sequent(
    pool: &TermPool,
    rule: &Rule,
    seq: &Sequent,
    b: &mut Bindings,
    k: &mut dyn FnMut(&Bindings) -> ControlFlow<()>,
) -> ControlFlow<()> {
    sequent_steps(pool, rule, seq, None, false, b, k)
}

/// Like [`match_sequent`], with the find part on `side` matched only against the formula at
/// `index` of that side (a part on the other side still ranges over its side). This is how the
/// candidates of [`RuleIndex::sequent_candidates`](crate::RuleIndex::sequent_candidates) are
/// matched. Rules without a find part on `side` do not match.
pub fn match_sequent_at(
    pool: &TermPool,
    rule: &Rule,
    seq: &Sequent,
    side: Side,
    index: usize,
    b: &mut Bindings,
    k: &mut dyn FnMut(&Bindings) -> ControlFlow<()>,
) -> ControlFlow<()> {
    sequent_steps(pool, rule, seq, Some((side, index)), false, b, k)
}

/// Only the `\find` part of [`match_sequent_at`] (see [`match_term_find`]). The find formulas
/// are in [`Bindings::matched`].
pub fn match_sequent_find_at(
    pool: &TermPool,
    rule: &Rule,
    seq: &Sequent,
    side: Side,
    index: usize,
    b: &mut Bindings,
    k: &mut dyn FnMut(&Bindings) -> ControlFlow<()>,
) -> ControlFlow<()> {
    sequent_steps(pool, rule, seq, Some((side, index)), true, b, k)
}

/// Completes a match of the `\find` alone (from [`match_term_find`] or
/// [`match_sequent_find_at`], kept in `b`): matches the `\assumes` patterns against `seq`, then
/// checks the conditions, and calls `k` for each complete match. The positions of the find
/// formulas in [`Bindings::matched`] are not read; they are those of the sequent the find was
/// matched in (see [`Bindings::set_matched_index`]).
///
/// With `focus = Some((a, i))`, only the matches in which pattern `a` matches the formula `i` of
/// its side and no earlier pattern of that side matches it, as in [`match_no_find_at`]: for a
/// new formula, trying every pattern of its side yields each match that uses it once.
pub fn match_assumes(
    pool: &TermPool,
    rule: &Rule,
    seq: &Sequent,
    focus: Option<(usize, usize)>,
    b: &mut Bindings,
    k: &mut dyn FnMut(&Bindings) -> ControlFlow<()>,
) -> ControlFlow<()> {
    if focus.is_some_and(|(a, _)| a >= rule.assumes().len()) {
        return ControlFlow::Continue(());
    }
    let cx = Ctx {
        pool,
        rule,
        seq,
        focus,
        find_only: false,
    };
    let mark = b.mark();
    let r = cx.steps(b, &[], 0, k);
    b.undo(mark);
    r
}

fn sequent_steps(
    pool: &TermPool,
    rule: &Rule,
    seq: &Sequent,
    focus: Option<(Side, usize)>,
    find_only: bool,
    b: &mut Bindings,
    k: &mut dyn FnMut(&Bindings) -> ControlFlow<()>,
) -> ControlFlow<()> {
    let Find::Sequent { ante, succ } = rule.find() else {
        return ControlFlow::Continue(());
    };
    // the antecedent part first: that is the order of `Bindings::matched`
    let mut find = [FindStep {
        side: Side::Antecedent,
        pat: PatId(0),
        at: None,
    }; 2];
    let mut n = 0;
    let mut focused = focus.is_none();
    for (side, pat) in [(Side::Antecedent, ante), (Side::Succedent, succ)] {
        let Some(pat) = pat else { continue };
        let at = match focus {
            Some((s, i)) if s == side => {
                focused = true;
                Some(i)
            }
            _ => None,
        };
        find[n] = FindStep { side, pat, at };
        n += 1;
    }
    if !focused {
        return ControlFlow::Continue(());
    }
    let cx = Ctx {
        pool,
        rule,
        seq,
        focus: None,
        find_only,
    };
    let mark = b.mark();
    let r = cx.steps(b, &find[..n], 0, k);
    b.undo(mark);
    r
}

/// Finds all matches of a rule without `\find` ([`Find::None`]) in `seq`: its `\assumes` patterns
/// against the formulas of their sides, then the conditions. A rule without `\assumes` matches
/// once (with the bindings set before). Rules with a find do not match. Otherwise as
/// [`match_term`].
pub fn match_no_find(
    pool: &TermPool,
    rule: &Rule,
    seq: &Sequent,
    b: &mut Bindings,
    k: &mut dyn FnMut(&Bindings) -> ControlFlow<()>,
) -> ControlFlow<()> {
    no_find_steps(pool, rule, seq, None, b, k)
}

/// Like [`match_no_find`], only the matches in which `\assumes` pattern `assumes` matches the
/// formula at `index` of its side and no earlier pattern of that side matches it. For a new
/// formula `f`, calling this for each `(rule, assumes)` of
/// [`RuleIndex::assumes_candidates`](crate::RuleIndex::assumes_candidates) yields every match
/// that uses `f` exactly once. (A match that uses two new formulas is found for each of them.)
pub fn match_no_find_at(
    pool: &TermPool,
    rule: &Rule,
    seq: &Sequent,
    assumes: usize,
    index: usize,
    b: &mut Bindings,
    k: &mut dyn FnMut(&Bindings) -> ControlFlow<()>,
) -> ControlFlow<()> {
    if assumes >= rule.assumes().len() {
        return ControlFlow::Continue(());
    }
    no_find_steps(pool, rule, seq, Some((assumes, index)), b, k)
}

fn no_find_steps(
    pool: &TermPool,
    rule: &Rule,
    seq: &Sequent,
    focus: Option<(usize, usize)>,
    b: &mut Bindings,
    k: &mut dyn FnMut(&Bindings) -> ControlFlow<()>,
) -> ControlFlow<()> {
    let Find::None = rule.find() else {
        return ControlFlow::Continue(());
    };
    let cx = Ctx {
        pool,
        rule,
        seq,
        focus,
        find_only: false,
    };
    let mark = b.mark();
    let r = cx.steps(b, &[], 0, k);
    b.undo(mark);
    r
}
