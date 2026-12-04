//! Candidates: the matches of automatic rules in a goal, and the order they are chosen in.

use std::cmp::Ordering;

use dale_logic::{Bindings, PosInOccurrence, Rule, RuleId, RuleIndex, Side, TermPool};

use crate::cost::Cost;

/// A match of an automatic rule in a goal, with its cost. Positions refer to the goal's sequent.
#[derive(Clone, Debug)]
pub struct Candidate {
    pub rule: RuleId,
    /// Where a term `\find` matched; `None` for the other rules (see [`Bindings::matched`]).
    pub find: Option<PosInOccurrence>,
    pub bindings: Bindings,
    /// The cost from the cost model.
    pub cost: Cost,
    /// The depth of the node where the newest formula the candidate uses entered the sequent.
    pub birth: u32,
    /// `cost` plus the age term: what candidates are compared by first.
    pub key: Cost,
    /// For an instance of a match of a rule with free schema variables
    /// ([`CostModel::instances`](crate::CostModel::instances)), its place among the instances
    /// of that match; `None` for the other candidates, and for the match itself.
    pub instance: Option<u32>,
}

impl Candidate {
    /// The order candidates are chosen in, least first: `key`, then the tie-break of the crate
    /// documentation.
    pub fn cmp_key(&self, o: &Candidate) -> Ordering {
        self.key
            .cmp(&o.key)
            .then(self.rule.cmp(&o.rule))
            .then_with(|| cmp_pos(self.find.as_ref(), o.find.as_ref()))
            .then_with(|| {
                let side = |s: Side| s == Side::Succedent;
                let m = |c: &Candidate| {
                    c.bindings
                        .matched()
                        .iter()
                        .map(|&(s, i)| (side(s), i))
                        .collect::<Vec<_>>()
                };
                m(self).cmp(&m(o))
            })
            .then(self.instance.cmp(&o.instance))
    }
}

fn cmp_pos(a: Option<&PosInOccurrence>, b: Option<&PosInOccurrence>) -> Ordering {
    let k = |p: &PosInOccurrence| (p.side == Side::Succedent, p.index);
    match (a, b) {
        (Some(a), Some(b)) => k(a)
            .cmp(&k(b))
            .then_with(|| a.term_pos.as_slice().cmp(b.term_pos.as_slice())),
        (a, b) => a.is_some().cmp(&b.is_some()),
    }
}

/// What building an agenda needs besides the goal.
pub(crate) struct Env<'a, C> {
    pub pool: &'a TermPool,
    pub rules: &'a [Rule],
    /// An index of the automatic rules only.
    pub index: &'a RuleIndex,
    pub costs: &'a C,
    pub age_weight: i64,
}

impl<C: crate::CostModel> Env<'_, C> {
    /// Whether matches of `rule` are bases for instances rather than candidates: the rule has
    /// free schema variables (so the cost model [instantiates](crate::CostModel::instantiates)
    /// it, or it would not be in the index).
    pub fn is_open(&self, rule: RuleId) -> bool {
        !self.rules[rule as usize].free_svs().is_empty()
    }
}

pub(crate) fn side_ix(side: Side) -> usize {
    match side {
        Side::Antecedent => 0,
        Side::Succedent => 1,
    }
}
