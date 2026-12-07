//! What a goal knows about the path from the root to it: the rule applications on its branch.
//! Read by the costs of the `history` stage (the guards `no_duplicate_app`,
//! `eq_no_duplicate_app` and `no_duplicate_app_mod_pos`), and kept only if the cost model needs it
//! ([`CostModel::needs_history`](crate::CostModel::needs_history)).
//!
//! The branch's steps form a persistent list, newest first: a child shares its parent's list and
//! adds one step, so siblings share everything above them, and a goal handed to another worker
//! takes its history along (the terms in it were made before the pool was forked).
//!
//! The guards ask whether a rule was applied with given bindings ([`History::applied`]), for
//! every candidate and instance on every goal, so the steps are also indexed by rule and
//! instantiation. The index is a stack of hash maps (*layers*), newest on top: a goal adds its
//! steps to the top layer while it alone owns it, and a goal whose top layer is shared (with
//! a sibling, after a branching step) starts a new layer on top of it. A lookup asks each layer,
//! so it costs one hash lookup per layer, and the stack is flattened into one layer when it grows
//! deeper than [`MAX_LAYERS`].

use std::sync::{Arc, Weak};

use crate::hash::FxMap;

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

/// The most layers of the index before it is flattened into one.
const MAX_LAYERS: usize = 8;

/// Where the steps with one rule and instantiation found their `\find`.
type Finds = smallvec::SmallVec<[FindAt; 1]>;

/// One layer of the index: the steps one goal (and its first descendants) added, and the layers
/// below.
#[derive(Default)]
struct Layer {
    steps: FxMap<(RuleId, Instantiation), Finds>,
    below: Option<Arc<Layer>>,
    /// The number of layers below this one.
    depth: usize,
}

/// A point of a branch: its steps so far. It does not keep them alive.
#[derive(Clone, Default)]
pub(crate) struct Mark(Option<Weak<Link>>);

impl std::fmt::Debug for Mark {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Mark")
    }
}

/// The rule applications on the branch of a goal, newest first. Cheap to clone.
#[derive(Clone, Default)]
pub struct History {
    head: Option<Arc<Link>>,
    /// `None` while there are no steps.
    index: Option<Arc<Layer>>,
}

impl std::fmt::Debug for History {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_list().entries(self.steps()).finish()
    }
}

impl History {
    /// This history with `step` added (the history of a child of the goal).
    pub fn with(&self, step: StepRecord) -> History {
        let mut h = self.clone();
        h.push(step);
        h
    }

    /// Adds `step`: in place in the top layer of the index if this history alone owns it.
    pub fn push(&mut self, step: StepRecord) {
        let key = (step.rule, step.inst.clone());
        let find = step.find.clone();
        let top = match self.index.take() {
            None => Arc::new(Layer::default()),
            Some(top) if Arc::strong_count(&top) == 1 => top,
            // shared with a sibling: a new layer on top, or one flat layer if the stack is deep
            Some(below) => Arc::new(if below.depth + 1 >= MAX_LAYERS {
                flatten(&below)
            } else {
                Layer {
                    steps: FxMap::default(),
                    depth: below.depth + 1,
                    below: Some(below),
                }
            }),
        };
        Arc::get_mut(self.index.insert(top))
            .expect("the top layer is this history's own")
            .steps
            .entry(key)
            .or_default()
            .push(find);
        self.head = Some(Arc::new(Link {
            step,
            prev: self.head.take(),
        }));
    }

    /// The point this branch has reached.
    pub(crate) fn mark(&self) -> Mark {
        Mark(self.head.as_ref().map(Arc::downgrade))
    }

    /// Calls `f` with the rule of every step of this branch after `mark`, newest first. Returns
    /// `false` if `mark` is not on this branch (after calling `f` for every step).
    pub(crate) fn rules_since(&self, mark: &Mark, mut f: impl FnMut(RuleId)) -> bool {
        // a step that is still alive has a unique address (and a weak mark keeps the allocation,
        // so its address is not reused while the mark exists)
        let at = mark.0.as_ref().map(Weak::as_ptr);
        let mut cur = self.head.as_ref();
        while let Some(l) = cur {
            if at == Some(Arc::as_ptr(l)) {
                return true;
            }
            f(l.step.rule);
            cur = l.prev.as_ref();
        }
        at.is_none()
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
        let Some(top) = &self.index else {
            return false;
        };
        let key = (rule, b.instantiation());
        let mut layer = Some(&**top);
        while let Some(l) = layer {
            if let Some(finds) = l.steps.get(&key)
                && find.is_none_or(|f| finds.contains(f))
            {
                return true;
            }
            layer = l.below.as_deref();
        }
        false
    }
}

/// One layer with the steps of `top` and all layers below it.
fn flatten(top: &Layer) -> Layer {
    let mut steps: FxMap<(RuleId, Instantiation), Finds> = FxMap::default();
    let mut layer = Some(top);
    while let Some(l) = layer {
        for (k, finds) in &l.steps {
            steps
                .entry(k.clone())
                .or_default()
                .extend(finds.iter().cloned());
        }
        layer = l.below.as_deref();
    }
    Layer {
        steps,
        below: None,
        depth: 0,
    }
}

impl Drop for Layer {
    /// Without recursion, as for the list.
    fn drop(&mut self) {
        let mut cur = self.below.take();
        while let Some(l) = cur {
            cur = match Arc::try_unwrap(l) {
                Ok(mut layer) => layer.below.take(),
                Err(_) => None,
            };
        }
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
