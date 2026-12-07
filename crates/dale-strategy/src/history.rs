//! What a goal knows about the path from the root to it: the rule applications on its branch.
//! Read by the costs of the `history` stage (the guards `no_duplicate_app`,
//! `eq_no_duplicate_app` and `no_duplicate_app_mod_pos`), and kept only if the cost model needs it
//! ([`CostModel::needs_history`](crate::CostModel::needs_history)).
//!
//! The branch's steps form a persistent list, newest first: a child shares its parent's list and
//! adds one step, so siblings share everything above them, and a goal handed to another worker
//! takes its history along (the terms in it were made before the pool was forked).
//!
//! TODO: an index by rule, if theories with many guarded rules make walking the branch slow.

use std::sync::Arc;

use dale_logic::{
    Bindings, Find, Instantiation, PosInOccurrence, PosInTerm, Rule, RuleId, Sequent, Side, TermIdx,
};

/// Where a step's `\find` was: the formula and position of a term find, or the formulas of a
/// sequent find (antecedent first).
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum FindAt {
    None,
    Term(Side, TermIdx, PosInTerm),
    Formulas(Box<[(Side, TermIdx)]>),
}

impl FindAt {
    /// Where the find of a match of `rule` in `seq` is: at `find` for a term find; for a
    /// sequent find, the first formulas of `b`'s [`matched`](Bindings::matched).
    pub fn of(rule: &Rule, seq: &Sequent, find: Option<&PosInOccurrence>, b: &Bindings) -> FindAt {
        match rule.find() {
            Find::Term(_) => match find {
                Some(p) => {
                    FindAt::Term(p.side, seq.semisequent(p.side)[p.index], p.term_pos.clone())
                }
                None => FindAt::None,
            },
            Find::Sequent { ante, succ } => {
                let n = ante.is_some() as usize + succ.is_some() as usize;
                FindAt::Formulas(
                    b.matched()[..n]
                        .iter()
                        .map(|&(s, i)| (s, seq.semisequent(s)[i as usize]))
                        .collect(),
                )
            }
            Find::None => FindAt::None,
        }
    }
}

/// One rule application on a branch.
#[derive(Debug)]
pub struct StepRecord {
    pub rule: RuleId,
    pub find: FindAt,
    pub inst: Instantiation,
}

struct Link {
    step: StepRecord,
    prev: Option<Arc<Link>>,
}

/// The rule applications on the branch of a goal, newest first. Cheap to clone.
#[derive(Clone, Default)]
pub struct History {
    head: Option<Arc<Link>>,
}

impl std::fmt::Debug for History {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_list().entries(self.steps()).finish()
    }
}

impl History {
    /// This history with `step` added (the history of a child of the goal).
    pub fn with(&self, step: StepRecord) -> History {
        History {
            head: Some(Arc::new(Link {
                step,
                prev: self.head.clone(),
            })),
        }
    }

    /// The steps, newest first.
    pub fn steps(&self) -> impl Iterator<Item = &StepRecord> {
        let mut cur = self.head.as_deref();
        std::iter::from_fn(move || {
            let l = cur?;
            cur = l.prev.as_deref();
            Some(&l.step)
        })
    }

    /// Whether `rule` was applied on the branch with the instantiation `b`, at `find` (any
    /// find if `None`).
    pub fn applied(&self, rule: RuleId, b: &Bindings, find: Option<&FindAt>) -> bool {
        self.steps().any(|s| {
            s.rule == rule && find.is_none_or(|f| *f == s.find) && b.is_instantiation(&s.inst)
        })
    }
}

impl Drop for History {
    /// Without recursion: a branch can be millions of steps long.
    fn drop(&mut self) {
        let mut cur = self.head.take();
        while let Some(l) = cur {
            cur = match Arc::try_unwrap(l) {
                Ok(mut link) => link.prev.take(),
                Err(_) => None,
            };
        }
    }
}
