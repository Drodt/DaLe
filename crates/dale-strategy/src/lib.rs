//! Automatic proof search: a best-first strategy over the rules of a [`Theory`].
//!
//! On every open goal the strategy collects the *candidates*, the applications of automatic
//! rules that match the goal's sequent, gives each a cost ([`CostModel`]), and applies the
//! cheapest. The candidates of a goal form its [`Agenda`]. Goals are worked on depth-first.
//!
//! Each goal keeps its candidates in an [`Agenda`] made from its parent's (step 3 of the
//! strategy design): a step only matches the formulas it put in, and only drops the candidates
//! of the formulas it took out, so it costs time in proportion to what it changed rather than to
//! the size of the goal. A match cache shared by all goals matches each distinct subterm once.
//! With [`Config::incremental`] off, the candidates are computed from scratch on every goal (step
//! 2), which must give the same proof; [`Config::check_agendas`] compares the two on every goal.
//!
//! With [`Config::threads`] above 1, several workers search in parallel (step 4), each with its
//! own pool and goals, handing goals over on request (see the `parallel` module). The proof is
//! the one of the sequential prover, node for node, for any number of workers.
//!
//! Costs that read the rest of the sequent or the proof history (the `sequent` and `history`
//! stages; [`CostModel::is_volatile`]) are computed again on every goal before it chooses (step
//! 5), so the candidate applied is always the one with the least cost in the goal as it is. Each
//! goal carries its branch's [`History`] if the cost model needs it.
//!
//! Rules with free schema variables ([`Rule::free_svs`](dale_logic::Rule::free_svs), e.g. `t` of
//! `allLeft`, or `cut`) are instantiated by the cost model (KeY's *instantiation* phase,
//! `instantiateApp`): their matches are kept as *bases*, and on every goal, before it chooses,
//! [`CostModel::instances`] turns each base into instances, each with its own cost. An instance
//! competes with the other candidates like any of them; the bases themselves are never applied.
//!
//! The compiled costs instantiate a rule whose ruleset says `instantiate t from triggers(find)
//! { cost }` (std's `gamma`): the triggers of the quantified formula ([`triggers::select`]) are
//! matched against the closed terms of the goal ([`matching`]), as KeY's trigger-based term
//! generators do, one variable per step.
//!
//! Still to come:
//! * TODO: for `gamma`: unification of triggers with existential variables, instances for
//!   `exRight` (whose formula is existential), theory support (KeY's `*TheorySupport`), and
//!   remembering the instances of the inner variables of `all x. all y. phi`.
//! * TODO: KeY's *approval* phase (`isApprovedApp`, checked again right before an application is
//!   carried out, e.g. `cut_direct`'s "no better cut position" by `cutPriority`, or `beta`'s
//!   splitting options). An approval-only veto can be written as a `guard` in the cost (as for
//!   `apply_equations`); instances need none, since they are computed anew on every goal.
//!
//! # Choosing a candidate
//!
//! The candidate with the least *key* is applied. The key is, in order:
//!
//! 1. the cost from the [`CostModel`] plus the *age term*: `age_weight` times the candidate's
//!    birth, which is the depth of the proof node where the newest formula the candidate uses
//!    entered the sequent (KeY's `AgeFeature`). Older candidates win among equal costs, and a
//!    candidate is not pushed back forever by a stream of cheaper new ones;
//! 2. a tie-break that only depends on the candidate: the rule number, then the side, position
//!    and term position of the `\find`, then the formulas of the `\assumes`, then, for
//!    instances, the order in which [`CostModel::instances`] offered them.
//!
//! Everything the choice reads belongs to the goal itself, so the proof does not depend on the
//! order in which goals are worked on. That is what parallel search relies on.
//!
//! TODO: profile the effect of the age term carefully (on by default, as in KeY); see
//! [`Config::age_weight`].
//!
//! # What is automatic
//!
//! A rule is automatic if the cost model says so ([`CostModel::is_automatic`]) and, if it has free
//! schema variables, the model [instantiates](CostModel::instantiates) it. A candidate whose cost
//! is [`Cost::TOP`] is never applied.
//!
//! # Costs
//!
//! [`CompiledCosts`] is the theory's own cost model: the `\rulesets` and `\costs` sections
//! compiled per rule (step 1 of the design). The cost of a rule is the sum over its rulesets, as
//! in KeY; what a rule determines is folded at compile time, the rest is evaluated once per
//! candidate. Rules whose costs need builtins that are not supported yet are not automatic, and
//! [`CompiledCosts::diags`] lists them. [`RulesetCosts`] gives every ruleset a fixed cost from a
//! table instead, e.g. to try other costs without changing the theory.
//!
//! [`Theory`]: dale_theory::Theory

mod agenda;
mod cache;
mod candidate;
mod compiled;
mod cost;
mod eval;
mod hash;
mod history;
pub mod matching;
mod parallel;
mod prover;
mod quant;
mod rebuild;
pub mod triggers;

pub use agenda::Agenda;
pub use candidate::Candidate;
pub use compiled::CompiledCosts;
pub use cost::{Cost, CostCtx, CostModel, InstCtx, Instance, RulesetCosts};
pub use history::{FindAt, History, StepRecord};
pub use matching::InstCache;
pub use prover::{Config, Outcome, prove, prove_theory};
