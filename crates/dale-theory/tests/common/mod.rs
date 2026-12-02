//! Shared by the tests: loading the standard library's `Prop` (`std::Prop`) with a few atoms.
//! The proof search tests are in `dale-strategy`, whose shared module includes this one.
#![allow(dead_code)]

use dale_logic::*;
use dale_theory::Theory;

pub const ATOMS: usize = 4;

/// `std::Prop`, a theory `Atoms` with the predicates `p0`..`p3`, and the problem
/// `\\problem { .. <seq> }` that uses both.
pub fn prop_problem(seq: &str) -> Theory {
    prop_problem_with("", seq)
}

/// [`prop_problem`] with more declarations (such as `\\rules { .. }`) in the theory `Atoms`.
pub fn prop_problem_with(extra: &str, seq: &str) -> Theory {
    let atoms: Vec<String> = (0..ATOMS).map(|i| format!("p{i};")).collect();
    let text = format!(
        "\\theory Atoms {{\n  \\use std::Prop::*;\n  \\predicates {{ {} }}\n{extra}\n}}\n\\problem {{\n  \\use std::Prop::*;\n  \\use Atoms::*;\n  {seq}\n}}\n",
        atoms.join(" ")
    );
    Theory::load_text("PropTest.dale", text).unwrap_or_else(|e| panic!("{e}"))
}

/// [`prop_problem`] and its sequent.
pub fn prop_goal(seq: &str) -> (Theory, Sequent) {
    let th = prop_problem(seq);
    let s = th.problem.clone().expect("a problem");
    (th, s)
}
