//! Hash-consed logical terms, sorts and operators.
//!
//! A [`Signature`] declares (possibly generic) sorts and operators; a [`TermPool`] holds the
//! *instantiated* sorts (`Seq<int>`), operators (`ifThenElse<int>`, `var<int>(0)`) and terms. Terms
//! are shared: building the same operator application twice yields the same [`TermIdx`].
//!
//! Variables are de Bruijn indices (the bound variable operator `var<S>(n)`), and binders
//! (`all<S>{S: 0}(Formula)`) only say in which arguments they bind a variable, and its sort. One
//! binder binds one variable, possibly in several arguments.
//!
//! The crate knows nothing about a specific logic; only the roles of the `\top` and `\formula`
//! sorts and the shape of the bound variable operator are fixed.
//!
//! Rules have a separate pattern layer ([`Rule`], [`RuleBuilder`]) that is matched against pool
//! terms and sequents ([`match_term`], [`match_sequent`], [`match_sequent_at`], and for rules
//! without `\find` [`match_no_find`], [`match_no_find_at`]); a [`RuleIndex`] finds the rules that
//! can match a term or a top-level formula. Schema variables that no pattern binds (`cutFormula`)
//! are supplied with [`Bindings::set`]. A strategy that keeps matches across goals matches the
//! `\find` alone ([`match_term_find`], [`match_sequent_find_at`]) and completes it against each
//! goal's sequent with [`match_assumes`].
//!
//! A [`TermOrder`] compares terms (a lexicographic path ordering over a precedence of the
//! operators that theories declare relatively).
//!

mod apply;
mod arena;
pub mod arith_shape;
mod display;
mod error;
mod ids;
mod index;
mod matcher;
pub mod numeral;
mod order;
mod pattern;
mod pool;
mod pos;
mod proof;
mod sequent;
mod sig;
mod subst;
mod table;

#[cfg(test)]
mod tests;

pub use apply::{Applied, ApplyError, apply_rule, apply_rule_at, instance_is};
pub use display::Show;
pub use error::LogicError;
pub use ids::{NodeId, OpDeclId, OpIdx, SortDeclId, SortIdx, StepId, TermIdx, ViewId};
pub use index::{AssumesRef, RuleId, RuleIndex};
pub use matcher::{
    Bindings, Instantiation, SetError, match_assumes, match_no_find, match_no_find_at,
    match_sequent, match_sequent_at, match_sequent_find_at, match_term, match_term_find,
};
pub use num_bigint::BigInt;
pub use numeral::{EvalOp, Numerals, Value};
pub use order::TermOrder;
pub use pattern::{
    Assumes, Cond, Find, GenPat, MetaPat, PatId, PatNode, PatternError, Rule, RuleBuilder, SortReq,
    SvDecl, SvId, SvKind,
};
pub use pattern::{GenTmpl, GoalTemplate, Replace, TmplId, TmplNode};
pub use pool::{Checkpoint, FrozenPool, OpData, SortData, Term, TermPool};
pub use pos::{PosInOccurrence, PosInTerm, SortCheck, SubtermWalk};
pub use proof::{Application, Branch, NewIds, Node, NodeRange, ProofError, ProofTree, Step};
pub use sequent::{
    Edited, NewFormulas, SemiChange, Semisequent, Sequent, SequentChange, SequentError, Side,
    SideEdit,
};
pub use sig::{
    Binding, GenParam, MetaKind, MetaValue, OpDecl, OpFlags, OpKind, SigError, Signature,
    SignatureBuilder, SkolemId, SortDecl, SortKind, SortPat, binds_arg,
};
