//! Costs of rule applications.

use std::fmt;
use std::ops::Add;

use dale_logic::{Bindings, PosInOccurrence, Rule, RuleId, Sequent, SvId, TermIdx, TermPool};
use dale_theory::Theory;

use crate::history::History;
use crate::matching::InstCache;

/// The cost of a rule application: smaller is preferred. [`Cost::TOP`] is infinite: such an
/// application is never chosen. Addition saturates and `TOP` absorbs everything.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Cost(pub i64);

impl Cost {
    pub const TOP: Cost = Cost(i64::MAX);
    pub const ZERO: Cost = Cost(0);

    pub fn is_top(self) -> bool {
        self == Cost::TOP
    }
}

impl Add for Cost {
    type Output = Cost;
    fn add(self, o: Cost) -> Cost {
        if self.is_top() || o.is_top() {
            Cost::TOP
        } else {
            // saturating at the bottom too; at the top it must not turn into `TOP` by accident
            Cost(self.0.saturating_add(o.0).min(i64::MAX - 1))
        }
    }
}

impl fmt::Display for Cost {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.is_top() {
            f.write_str("top")
        } else {
            write!(f, "{}", self.0)
        }
    }
}

/// What a cost can depend on: one candidate in its goal.
pub struct CostCtx<'a> {
    pub pool: &'a TermPool,
    pub rule_id: RuleId,
    pub rule: &'a Rule,
    pub seq: &'a Sequent,
    /// Where a term `\find` matched; `None` for sequent finds and rules without find (their
    /// formulas are in [`Bindings::matched`]).
    pub find: Option<&'a PosInOccurrence>,
    pub bindings: &'a Bindings,
    /// The goal's branch: given for [volatile](CostModel::is_volatile) rules (empty unless the
    /// model [needs it](CostModel::needs_history)), `None` for the others.
    pub hist: Option<&'a History>,
}

/// What the instances of a rule's free schema variables can depend on: a match of the rule in
/// its goal, with the free schema variables unbound (see [`CostModel::instances`]).
pub struct InstCtx<'a> {
    pub rule_id: RuleId,
    pub rule: &'a Rule,
    pub seq: &'a Sequent,
    /// Where a term `\find` matched, as in [`CostCtx::find`].
    pub find: Option<&'a PosInOccurrence>,
    /// The match, without the free schema variables.
    pub bindings: &'a Bindings,
    /// The goal's branch (empty unless the model [needs it](CostModel::needs_history)).
    pub hist: &'a History,
}

/// An instance of the free schema variables of a match ([`Rule::free_svs`]): a closed term for
/// each, and the cost of the application with them.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Instance {
    pub terms: Vec<(SvId, TermIdx)>,
    pub cost: Cost,
}

/// Assigns costs to candidates.
///
/// The cost of a candidate of a rule that is not [volatile](Self::is_volatile) is computed once,
/// when the candidate is found, and kept while its formulas stay in the goal (see
/// [`Agenda`](crate::Agenda)). Such a cost may depend on the rule, the bindings, the formulas
/// the candidate uses and the position of the find in its formula (the `taclet`, `app` and
/// `formula` stages of the cost language), but not on other formulas, on where the formulas are
/// in the sequent, or on the proof history. The cost of a candidate of a volatile rule may: it
/// is computed again on every goal, before the goal chooses (the `sequent` and `history`
/// stages).
pub trait CostModel {
    /// Whether the strategy considers `rule` at all. Rules that are not are never matched.
    fn is_automatic(&self, rule: RuleId) -> bool;

    /// The cost of a candidate of an automatic rule.
    fn cost(&self, cx: &CostCtx<'_>) -> Cost;

    /// Whether the cost of `rule`'s candidates reads the rest of the sequent or the history, so
    /// that it has to be computed on every goal.
    fn is_volatile(&self, _rule: RuleId) -> bool {
        false
    }

    /// Whether the cost of a [volatile](Self::is_volatile) rule's candidates reads the rest of the
    /// sequent. If not, it reads only the history, and only the steps of the branch that apply
    /// `rule` itself (as the guards `no_duplicate_app` and `no_duplicate_app_mod_pos` do): the
    /// cost of a candidate then stays what it is until the branch applies `rule` again, and the
    /// agenda keeps it until then. The default says yes, which is always right.
    fn reads_sequent(&self, rule: RuleId) -> bool {
        self.is_volatile(rule)
    }

    /// Whether the cost of the candidate `cx` of a [volatile](Self::is_volatile) rule is
    /// [`Cost::TOP`] on every goal that has its formulas: whatever the history says, as the cost
    /// only reads it to veto (the guards). The agenda then drops the candidate when it is found,
    /// instead of computing its cost on goal after goal. `cx.hist` is `None`. The default says
    /// no, which is always right.
    fn always_top(&self, _cx: &CostCtx<'_>) -> bool {
        false
    }

    /// A cost that no candidate of the [volatile](Self::is_volatile) rule `rule` is below, if one
    /// is known. On a goal that has a cheaper candidate anyway, the agenda then does not compute
    /// the costs of the rule's candidates (see [`Agenda`](crate::Agenda)).
    fn least_cost(&self, _rule: RuleId) -> Option<Cost> {
        None
    }

    /// Whether some cost reads the [`History`] ([`CostCtx::hist`]); if not, the prover does not
    /// keep it.
    fn needs_history(&self) -> bool {
        false
    }

    /// Whether the model supplies the free schema variables of `rule` ([`Rule::free_svs`])
    /// through [`instances`](Self::instances). The strategy only considers a rule with free
    /// schema variables if it does (and the rule [is automatic](Self::is_automatic)).
    fn instantiates(&self, _rule: RuleId) -> bool {
        false
    }

    /// The instantiation phase (KeY's `instantiateApp`): the instances of the free schema
    /// variables of a match of a rule that the model [instantiates](Self::instantiates), each with
    /// its cost, pushed to `out`. Called on every goal before it chooses, for every match whose
    /// [`cost`](Self::cost) (computed with the free schema variables unbound) is not
    /// [`Cost::TOP`]; that cost only decides whether the match is instantiated at all.
    ///
    /// An instance has to bind every free schema variable to a closed term that fits it
    /// ([`Bindings::set`]); others are dropped, as are those of cost [`Cost::TOP`]. New terms, such
    /// as a solved index, may be built in `pool`. The instances have to depend on the goal alone,
    /// and come in the same order whenever they are asked for: among instances of equal cost of one
    /// match, the earlier one is applied.
    ///
    /// The instances of a [volatile](Self::is_volatile) rule also pass through [`cost`](Self::cost),
    /// with the instance bound (and the history): one whose cost is [`Cost::TOP`] there is dropped.
    /// This is KeY's approval of instantiated applications (`isApprovedApp`): a guard such as
    /// `no_duplicate_app` in the rule's `\rulesets` keeps an instance the branch already applied
    /// from being applied again. (With the free schema variables unbound, such a guard passes.)
    ///
    /// `cache` belongs to the worker (and its pool): what the model keeps there between goals
    /// must be a function of the terms alone.
    fn instances(
        &self,
        _pool: &mut TermPool,
        _cache: &mut InstCache,
        _cx: &InstCtx<'_>,
        _out: &mut Vec<Instance>,
    ) {
    }
}

/// A fixed cost per ruleset: the cost of a rule is the sum of the costs of its rulesets. A rule
/// none of whose rulesets has a cost is not automatic; neither is one whose sum is `TOP`.
///
/// Costs from a table instead of the theory's `\rulesets` expressions (those are
/// [`CompiledCosts`](crate::CompiledCosts)), e.g. to try other costs without changing the theory.
#[derive(Clone, Debug)]
pub struct RulesetCosts {
    by_rule: Vec<Option<Cost>>,
}

impl RulesetCosts {
    /// Costs from `(ruleset name, cost)` pairs; rulesets that are not listed are ignored.
    pub fn from_table(th: &Theory, table: &[(&str, Cost)]) -> Self {
        let by_rule = th
            .info
            .iter()
            .map(|info| {
                let mut sum = None;
                for s in &info.rule_sets {
                    if let Some((_, c)) = table.iter().find(|(n, _)| *n == th.name(*s)) {
                        sum = Some(sum.unwrap_or(Cost::ZERO) + *c);
                    }
                }
                sum.filter(|c| !c.is_top())
            })
            .collect();
        RulesetCosts { by_rule }
    }

    /// The cost of every application of `rule`, if it is automatic.
    pub fn rule_cost(&self, rule: RuleId) -> Option<Cost> {
        self.by_rule.get(rule as usize).copied().flatten()
    }
}

impl CostModel for RulesetCosts {
    fn is_automatic(&self, rule: RuleId) -> bool {
        self.rule_cost(rule).is_some()
    }

    fn cost(&self, cx: &CostCtx<'_>) -> Cost {
        self.rule_cost(cx.rule_id).unwrap_or(Cost::TOP)
    }
}
