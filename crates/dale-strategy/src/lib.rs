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
//! Still to come, in the order of the design:
//! * TODO (step 4): parallel workers with work sharing (see the `prover` module);
//! * TODO (step 5): costs that depend on the sequent or the proof history, recomputed when such
//!   a candidate is chosen (see the `agenda` module);
//! * TODO: make rules like `replace_known_left` cheaper. Its `\find(b)` matches every formula
//!   subterm, and each waits for an `\assumes` formula, so the agenda keeps (and on removal drops)
//!   an entry per subterm: with the theory's own costs a step on `taut50` / `conj200` of the
//!   `prove_bench` example costs about 10 times as much as without these rules (the cost
//!   evaluation itself is negligible).
//! * TODO: rules with free schema variables (`cut`), offered per goal through a hook that supplies
//!   them.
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
//!    and term position of the `\find`, then the formulas of the `\assumes`.
//!
//! Everything the choice reads belongs to the goal itself, so the proof does not depend on the
//! order in which goals are worked on. That is what parallel search (later) relies on.
//!
//! TODO: profile the effect of the age term carefully (on by default, as in KeY); see
//! [`Config::age_weight`].
//!
//! # What is automatic
//!
//! A rule is automatic if the cost model says so ([`CostModel::is_automatic`]) and it has no free
//! schema variables (the strategy cannot supply them yet; this excludes `cut`). A candidate whose
//! cost is [`Cost::TOP`] is never applied.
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
mod prover;
mod rebuild;

pub use agenda::Agenda;
pub use candidate::Candidate;
pub use compiled::CompiledCosts;
pub use cost::{Cost, CostCtx, CostModel, RulesetCosts};
pub use prover::{Config, Outcome, prove, prove_theory};
