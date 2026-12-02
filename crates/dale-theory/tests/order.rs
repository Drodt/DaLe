//! The term order: `\termorder` declarations and the LPO.

use std::cmp::Ordering;

use dale_theory::{LoadError, Theory};

/// A theory `T` with `decls` added, and the problem `==> <goals>` where every goal is
/// `p(lhs, rhs)` (or `q(lhs, rhs)` for terms of different sorts).
const T: &str = r#"
\theory T {
  \sorts { \top Any; \formula Formula; \meta NUMBER; s; t; }
  \operators { \rigid all<S>{S: 0}(Formula) -> Formula; }
  \functions {
    \rigid \boundVar var<S>(NUMBER) -> S;
    a -> s; b -> s; z -> s; f(s) -> s; g(s, s) -> s; k -> t; \unique u -> s;
  }
  \predicates { p(s, s); q(Any, Any); }
"#;

fn load(decls: &str, goals: &str) -> Result<Theory, LoadError> {
    Theory::load_text(
        "T.dale",
        format!("{T} {decls} }}\n\\problem {{ \\use T::*; ==> {goals} }}"),
    )
}

/// How the two arguments of each goal compare.
fn compare(decls: &str, goals: &str) -> Vec<Option<Ordering>> {
    let th = load(decls, goals).unwrap_or_else(|e| panic!("{e}"));
    let seq = th.problem.clone().unwrap();
    seq.succedent()
        .iter()
        .map(|&f| {
            // below binders: the atom
            let mut f = f;
            while th.pool.subs_of(f).len() == 1 {
                f = th.pool.subs_of(f)[0];
            }
            let [l, r] = th.pool.subs_of(f) else { panic!() };
            th.order.compare(&th.pool, *l, *r)
        })
        .collect()
}

use Ordering::{Equal as E, Greater as G, Less as L};

#[test]
fn default_precedence_and_lpo() {
    assert_eq!(
        compare(
            "",
            "p(a, b), p(b, a), p(a, a), p(f(a), a), p(f(a), b), p(g(a, b), g(b, a)), \
             p(g(a, b), f(f(b))), p(u, a), q(k, a)"
        ),
        [
            // names
            Some(L),
            Some(G),
            Some(E),
            // a subterm is smaller
            Some(G),
            // `f` above `b` (arity)
            Some(G),
            // same symbol: lexicographic
            Some(L),
            // `g` above `f` (arity) and `g(a, b) > f(b)` because `g(a, b) > b`
            Some(G),
            // unique functions are smaller
            Some(L),
            // the sort `t` and `s` have the same depth: `k > a` by name
            Some(G),
        ]
    );
}

#[test]
fn literals_are_below_everything_else() {
    let lits = "\\termorder { \\literal z < f; }";
    assert_eq!(
        compare(
            lits,
            "p(z, a), p(f(a), a), p(f(a), b), p(g(a, a), f(f(f(a))))"
        ),
        [
            Some(L),
            // still a subterm
            Some(G),
            // `f` is a literal now: below `b`, so `f(a)` and `b` only compare through `a < b`
            Some(L),
            Some(G),
        ]
    );
    // declared pairs win over the default
    assert_eq!(
        compare("\\termorder { \\literal b < a; }", "p(a, b)"),
        [Some(G)]
    );
}

#[test]
fn declared_sorts_are_below_the_others() {
    assert_eq!(compare("", "q(k, a)"), [Some(G)]);
    assert_eq!(compare("\\termorder { \\sort t; }", "q(k, a)"), [Some(L)]);
    assert_eq!(
        compare("\\termorder { \\sort s < t; }", "q(k, a)"),
        [Some(G)]
    );
}

#[test]
fn bound_variables_are_above_everything_else() {
    assert_eq!(
        compare(
            "",
            "all<s>(p(var<s>(0), g(a, b))), all<s>(all<s>(p(var<s>(0), var<s>(1))))"
        ),
        [Some(G), Some(L)]
    );
}

#[test]
fn declarations_are_local_and_acyclic() {
    let err = |decls: &str| match Theory::load_text(
        "T.dale",
        format!("{T} }}\n\\theory U {{ \\use T::*; \\functions {{ c -> s; }} {decls} }}"),
    ) {
        Err(LoadError::Signature(ds)) => ds.join("\n"),
        Err(e) => panic!("{e}"),
        Ok(_) => String::new(),
    };
    // one own side is enough
    assert_eq!(err("\\termorder { \\literal a < c < b; }"), "");
    assert!(
        err("\\termorder { \\literal a < b; }").contains("neither side is declared by theory `U`"),
        "{}",
        err("\\termorder { \\literal a < b; }")
    );
    assert!(err("\\termorder { \\literal a; }").contains("a theory can only add its own symbols"));
    assert!(
        err("\\termorder { \\literal a < c; \\literal c < a; }").contains("`c < a` closes a cycle")
    );
    assert!(err("\\termorder { \\literal c < c; }").contains("closes a cycle"));
    assert!(
        err("\\termorder { \\sort NUMBER; }").contains("`NUMBER` is not a sort of the signature")
    );
}

#[test]
fn std_term_order() {
    let th = Theory::load_text("R.dale", "\\theory R { \\use std::RFOL::*; }")
        .unwrap_or_else(|e| panic!("{e}"));
    assert!(format!("{:?}", th.order).contains("Declared"));
}
