//! The match cache: the matches of the term-find rules at each term, shared by all goals.

use std::ops::ControlFlow;
use std::sync::Arc;

use crate::agenda::{Bufs, ChildBufs, determined};
use crate::matching::InstCache;
use dale_logic::{
    Bindings, Rule, RuleId, RuleIndex, Sequent, TermIdx, TermPool, match_term, match_term_find,
};

/// A match of a term-find rule at a term.
#[derive(Clone, Debug)]
pub(crate) struct TermMatch {
    pub rule: RuleId,
    pub bindings: Arc<Bindings>,
    /// The match is complete: the rule has no `\assumes`, and its conditions hold. Otherwise only
    /// the find matched, and the `\assumes` are matched per goal.
    pub complete: bool,
    /// Not complete, and the find determines the formula of every `\assumes` pattern
    /// ([`determined`]), as for `replace_known_left` (`\find(b)`, `\assumes(b ==>)`). Agendas
    /// do not keep such find matches: they look for them through [`MatchCache::req`] when a
    /// formula they may need comes in.
    pub keyed: bool,
}

/// The Bloom bit of a term in [`MatchCache::req`].
pub(crate) fn req_bit(t: TermIdx) -> u64 {
    1u64 << ((t.index() as u64).wrapping_mul(0x9E37_79B9_7F4A_7C15) >> 58)
}

#[derive(Clone, Copy, Debug, Default)]
struct Entry {
    /// `matches[start..start + len]`
    start: u32,
    len: u32,
    /// Some rule matches this term or one of its subterms.
    any: bool,
    /// The Bloom bits ([`req_bit`]) of the formulas the keyed matches at this term and below need.
    req: u64,
    filled: bool,
}

/// For every term looked at so far: the matches of the automatic term-find rules at it (the find
/// alone for rules with `\assumes`), and whether anything matches in the term at all.
///
/// The matches of a term-find rule at a term only depend on the term, since terms are hash-consed
/// and the conditions only read the bindings. So each distinct subterm is matched once, however
/// many formulas and goals it occurs in, and a walk over a formula skips the subterms in which
/// nothing matches (for propositional goals: everything below the top of each formula).
///
/// The cache belongs to one pool (and, with parallel search, to one worker): it is indexed by
/// [`TermIdx`]. It is only a speed-up: it returns the matches that matching would find.
///
/// What it found before the last [`share`](Self::share) lies in a read-only [`SharedMatches`],
/// which the cache of a worker whose pool is a fork of this one [starts from](Self::start): the
/// terms before a fork mean the same in both pools. Entries are looked up there first, then in
/// the cache's own part; the matches are numbered across both, the shared ones first.
///
/// TODO: the cache grows with every term seen and is never pruned. TODO: once costs or
/// conditions depend on the context of a term (polarity, the update or modality above it), that
/// context must become part of the key; KeY's `TermTacletAppIndexCacheSet` notes that sharing
/// entries across polarities once made its parallel prover nondeterministic.
#[derive(Default)]
pub(crate) struct MatchCache {
    /// The part found before the last [`share`](Self::share) (or [`start`](Self::start)).
    shared: Arc<SharedMatches>,
    /// The entries filled since, of terms without an entry in `shared`.
    entries: Vec<Entry>,
    /// The matches found since: `matches[k]` is the match `shared.matches.len() + k`.
    matches: Vec<TermMatch>,
    /// One `Bindings` per rule, reused (also by the agendas of the worker).
    scratch: Vec<Option<Bindings>>,
    out: Vec<RuleId>,
    /// The agendas' buffers.
    pub bufs: Bufs,
    pub child_bufs: ChildBufs,
    /// The instantiation phase's cache.
    pub inst: InstCache,
}

/// The entries and matches of a [`MatchCache`] at a fork of its pool: read-only, and shared by
/// the caches of the workers whose pools descend from the fork. Indexed as the cache is.
#[derive(Clone, Default)]
pub(crate) struct SharedMatches {
    entries: Vec<Entry>,
    matches: Vec<TermMatch>,
}

impl MatchCache {
    /// A `Bindings` for `rule` to match with; give it back with [`put`](Self::put).
    pub fn take(&mut self, rules: &[Rule], r: RuleId) -> Bindings {
        if self.scratch.len() < rules.len() {
            self.scratch.resize(rules.len(), None);
        }
        self.scratch[r as usize]
            .take()
            .unwrap_or_else(|| Bindings::new(&rules[r as usize]))
    }

    pub fn put(&mut self, r: RuleId, b: Bindings) {
        self.scratch[r as usize] = Some(b);
    }

    /// Forgets the matches of all terms, keeping the buffers, and starts from `shared`: for a
    /// worker that switches to a pool in which the same indices may denote other terms, a fork
    /// of the pool `shared` was [shared](Self::share) from.
    pub fn start(&mut self, shared: Arc<SharedMatches>) {
        self.shared = shared;
        self.entries.clear();
        self.matches.clear();
        self.inst.forget_terms();
    }

    /// Moves what the cache found into its shared part, and returns that, for the cache of a
    /// worker that works in a fork of the pool ([`start`](Self::start)). Copies the shared part
    /// if another cache uses it too.
    pub fn share(&mut self) -> Arc<SharedMatches> {
        if !self.entries.is_empty() {
            let sh = Arc::make_mut(&mut self.shared);
            // the numbers of the matches stay: ours come after the shared ones
            sh.matches.append(&mut self.matches);
            if sh.entries.len() < self.entries.len() {
                sh.entries.resize(self.entries.len(), Entry::default());
            }
            for (i, e) in self.entries.drain(..).enumerate() {
                if e.filled {
                    sh.entries[i] = e;
                }
            }
        }
        self.shared.clone()
    }

    /// The entry of `t`, if filled.
    #[inline]
    fn entry(&self, t: TermIdx) -> Option<&Entry> {
        let i = t.index();
        let e = match self.shared.entries.get(i) {
            Some(e) if e.filled => e,
            _ => self.entries.get(i)?,
        };
        e.filled.then_some(e)
    }

    /// A Bloom filter of the formulas that the keyed matches ([`TermMatch::keyed`]) at `t` or
    /// below need for their `\assumes`: if a formula `f` is one of them, `req(t)` has
    /// [`req_bit`]`(f)`. Fills the entries of `t` and its subterms as needed.
    pub fn req(&mut self, pool: &TermPool, rules: &[Rule], index: &RuleIndex, t: TermIdx) -> u64 {
        self.fill(pool, rules, index, t);
        self.entry(t).expect("filled").req
    }

    /// Like [`get`](Self::get), but the matches as a range of [`matches`](Self::matches), so that
    /// the cache can be used mutably in between.
    pub fn get_range(
        &mut self,
        pool: &TermPool,
        rules: &[Rule],
        index: &RuleIndex,
        t: TermIdx,
    ) -> (std::ops::Range<usize>, bool) {
        self.fill(pool, rules, index, t);
        let e = *self.entry(t).expect("filled");
        (e.start as usize..(e.start + e.len) as usize, e.any)
    }

    /// The `k`-th match of all.
    pub fn matches(&self, k: usize) -> &TermMatch {
        let n = self.shared.matches.len();
        if k < n {
            &self.shared.matches[k]
        } else {
            &self.matches[k - n]
        }
    }

    fn fill(&mut self, pool: &TermPool, rules: &[Rule], index: &RuleIndex, t: TermIdx) {
        if self.entry(t).is_some() {
            return;
        }
        // post-order without recursion: terms can be deep
        let mut todo = vec![(t, false)];
        while let Some((u, expanded)) = todo.pop() {
            if self.entry(u).is_some() {
                continue;
            }
            if !expanded {
                todo.push((u, true));
                for &s in pool.subs_of(u) {
                    if self.entry(s).is_none() {
                        todo.push((s, false));
                    }
                }
                continue;
            }
            let (n, local) = (self.shared.matches.len(), self.matches.len());
            self.match_at(pool, rules, index, u);
            let (start, len) = ((n + local) as u32, (self.matches.len() - local) as u32);
            let sub = |s: &TermIdx| self.entry(*s).expect("filled before");
            let any = len > 0 || pool.subs_of(u).iter().any(|s| sub(s).any);
            let mut req = 0;
            for s in pool.subs_of(u) {
                req |= sub(s).req;
            }
            for tm in &self.matches[local..] {
                if tm.keyed {
                    let rule = &rules[tm.rule as usize];
                    for j in 0..rule.assumes().len() {
                        req |= req_bit(determined(rule, &tm.bindings, j).expect("keyed"));
                    }
                }
            }
            if self.entries.len() <= u.index() {
                self.entries.resize(u.index() + 1, Entry::default());
            }
            self.entries[u.index()] = Entry {
                start,
                len,
                any,
                req,
                filled: true,
            };
        }
    }

    fn match_at(&mut self, pool: &TermPool, rules: &[Rule], index: &RuleIndex, t: TermIdx) {
        index.candidates(pool, t, &mut self.out);
        if self.out.is_empty() {
            return;
        }
        // the sequent is not read by rules without `\assumes`
        let empty = Sequent::new();
        let out = std::mem::take(&mut self.out);
        for &r in &out {
            let rule = &rules[r as usize];
            let complete = rule.assumes().is_empty();
            let mut b = self.take(rules, r);
            let matches = &mut self.matches;
            let mut k = |m: &Bindings| {
                let keyed = !complete
                    && (0..rule.assumes().len()).all(|j| determined(rule, m, j).is_some());
                matches.push(TermMatch {
                    rule: r,
                    bindings: Arc::new(m.clone()),
                    complete,
                    keyed,
                });
                ControlFlow::Continue(())
            };
            let _ = if complete {
                match_term(pool, rule, &empty, t, &mut b, &mut k)
            } else {
                match_term_find(pool, rule, t, &mut b, &mut k)
            };
            self.put(r, b);
        }
        self.out = out;
    }
}
