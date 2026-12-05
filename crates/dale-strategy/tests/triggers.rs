//! Trigger selection ([`dale_strategy::triggers`]) on formulas of the std theories, with the
//! operator roles their `\triggers` blocks declare.

mod common;

use common::*;
use dale_strategy::triggers::{Trigger, TriggerOps, select};
use dale_theory::Theory;

const DECLS: &str = "
  \\predicates { q(Any); r(Any); q2(Any, Any); }
  \\functions { c -> Any; f(Any) -> Any; g(Any, Any) -> Any; h(Any) -> Any; }
  \\triggers { \\preferEnclosing g(1); \\opaque h; }";

/// The triggers of the formula `f`, each printed, multi-triggers as `{a, b}`; `None` if `f` has
/// none (no universal quantifier on top).
fn triggers(f: &str) -> Option<Vec<String>> {
    let mut th: Theory = prop_problem_with(
        DECLS,
        &format!("\\use std::FOL::*; \\use std::Eq::*; \\use std::IfThenElse::*; {f} ==>"),
    );
    let formula = th.problem.as_ref().unwrap().antecedent()[0];
    let ops = TriggerOps::new(&th.triggers);
    let set = select(&mut th.pool, &ops, formula)?;
    // `var<Any>[k]` as written in the problem, `var(k)`
    let show = |t| {
        let s = th.pool.show_term(th.names(), t).to_string();
        let mut out = String::new();
        let mut rest = s.as_str();
        while let Some(i) = rest.find("var<Any>[") {
            let j = rest[i..].find(']').unwrap() + i;
            out.push_str(&rest[..i]);
            out.push_str(&format!("var({})", &rest[i + 9..j]));
            rest = &rest[j + 1..];
        }
        out.push_str(rest);
        out
    };
    Some(
        set.triggers
            .iter()
            .map(|t| match t {
                Trigger::Uni(u) => {
                    format!("{}{}", show(u.term), if u.needs_unify { " ~" } else { "" })
                }
                Trigger::Multi { elements, .. } => {
                    let es: Vec<String> = elements.iter().map(|e| show(e.term)).collect();
                    format!("{{{}}}", es.join(", "))
                }
            })
            .collect(),
    )
}

#[track_caller]
fn check(f: &str, want: &[&str]) {
    assert_eq!(triggers(f).unwrap(), want, "{f}");
}

#[test]
fn smallest_terms_with_the_variables() {
    // KeY's chain example: both the premise and the conclusion give a trigger
    check(
        "all<Any>(or(not(q(var(0))), q(f(var(0)))))",
        &["q(var(0))", "f(var(0))"],
    );
    // a trigger below satisfies the terms above it
    check("all<Any>(q(f(f(var(0)))))", &["f(var(0))"]);
    // a bare variable is no trigger, its predicate is
    check("all<Any>(r(var(0)))", &["r(var(0))"]);
}

#[test]
fn forbidden_and_preferred_enclosing() {
    // `eq` is no trigger (std `Eq`): its arguments are
    check("all<Any>(eq(f(var(0)), c))", &["f(var(0))"]);
    check("all<Any>(eq(var(0), c))", &[]);
    // `g(1)` is declared `\preferEnclosing`: at argument 1 the term around is a trigger too
    check(
        "all<Any>(q(g(c, f(var(0)))))",
        &["f(var(0))", "g(c, f(var(0)))"],
    );
    check("all<Any>(q(g(f(var(0)), c)))", &["f(var(0))"]);
}

#[test]
fn opaque_terms_are_not_looked_into() {
    check("all<Any>(q(h(f(var(0)))))", &["q(h(f(var(0))))"]);
}

#[test]
fn branches_are_read_separately() {
    // `ifThenElse(1, 2)` (std `IfThenElse`): once per branch and once as it is
    check(
        "all<Any>(q(ifThenElse<Any>(p0, var(0), c)))",
        &["q(var(0))", "ifThenElse<Any>(p0, var(0), c)"],
    );
}

#[test]
fn only_clauses_with_the_first_variable() {
    // x = var(1) (outer), y = var(0): the clause `q(y)` does not mention x
    check(
        "all<Any>(all<Any>(and(q(var(0)), r(var(1)))))",
        &["r(var(1))"],
    );
}

#[test]
fn multi_triggers_cover_the_clause() {
    // KeY's E4: no term has both variables, so they are bound by two elements
    check(
        "all<Any>(all<Any>(or(q(var(0)), r(var(1)))))",
        &["{q(var(0)), r(var(1))}"],
    );
    // `g(x, y)` binds both: a uni-trigger; `r(x)` alone covers nothing
    check(
        "all<Any>(all<Any>(or(q(g(var(1), var(0))), r(var(1)))))",
        &["g(var(1), var(0))"],
    );
    // minimal covers only: `{r(x), q(y)}` and `{r(x), f(y)}`, never one with a superfluous member
    check(
        "all<Any>(all<Any>(or(or(q(var(0)), r(var(1))), r(f(var(0))))))",
        &["{q(var(0)), r(var(1))}", "{r(var(1)), f(var(0))}"],
    );
}

#[test]
fn existential_variables_need_unification() {
    // x universal, y existential: `q2(x, y)` binds x, and matching it has to unify y
    check(
        "all<Any>(exists<Any>(q2(var(1), var(0))))",
        &["q2(var(1), var(0)) ~"],
    );
    assert_eq!(triggers("exists<Any>(q(var(0)))"), None);
}
