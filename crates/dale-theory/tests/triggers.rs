//! The `\triggers` declarations: the roles of operators in trigger selection.

use dale_theory::{LoadError, Theory};

const T: &str = r#"
\theory T {
  \sorts { \top Any; \formula Formula; \meta NUMBER; s; }
  \operators {
    \rigid all<S>{S: 0}(Formula) -> Formula;
    \rigid exists<S>{S: 0}(Formula) -> Formula;
    \rigid tt -> Formula; \rigid ff -> Formula; \rigid neg(Formula) -> Formula;
    \rigid conj(Formula, Formula) -> Formula; \rigid ite(Formula, s, s) -> s;
  }
  \functions {
    \rigid \boundVar var<S>(NUMBER) -> S;
    a -> s; f(s) -> s; g(s, s) -> s; h(s, s) -> s; k(s, s) -> s; m(s) -> s;
    z(s) -> s; d0(s) -> s; d1(s) -> s; d2(s) -> s; d3(s) -> s; d4(s) -> s;
    d5(s) -> s; d6(s) -> s; d7(s) -> s; d8(s) -> s; d9(s) -> s;
  }
  \predicates { p(s); le(s, s); lt(s, s); ge(s, s); gt(s, s); }
"#;

fn load(decls: &str) -> Result<Theory, LoadError> {
    Theory::load_text("T.dale", format!("{T} {decls} }}"))
}

fn err(decls: &str) -> String {
    match load(decls) {
        Err(LoadError::Signature(ds)) => ds.join("\n"),
        Err(e) => panic!("{e}"),
        Ok(_) => String::new(),
    }
}

#[test]
fn declarations_are_collected() {
    let th = load(
        "\\triggers {
           \\quantifiers all, exists; \\conjunction conj; \\negation neg; \\truth tt, ff;
           \\forbidden p; \\preferEnclosing g(1), f; \\branches ite(1, 2); \\opaque f;
         }",
    )
    .unwrap_or_else(|e| panic!("{e}"));
    let op = |n: &str| th.ops_named(n)[0];
    let tr = &th.triggers;
    assert_eq!(tr.universal, [op("all")]);
    assert_eq!(tr.existential, [op("exists")]);
    assert_eq!(tr.conjunction, [op("conj")]);
    assert!(tr.disjunction.is_empty());
    assert_eq!(tr.negation, [op("neg")]);
    assert_eq!(
        (&tr.truth[..], &tr.falsity[..]),
        (&[op("tt")][..], &[op("ff")][..])
    );
    assert_eq!(tr.forbidden, [op("p")]);
    assert_eq!(tr.prefer_enclosing.len(), 2);
    assert_eq!(tr.prefer_enclosing[0], (op("g"), Some(vec![1].into())));
    assert_eq!(tr.prefer_enclosing[1], (op("f"), None));
    assert_eq!(tr.branches, [(op("ite"), vec![1, 2].into())]);
    assert_eq!(tr.opaque, [op("f")]);
    assert!(load("").unwrap().triggers.is_empty());
}

#[test]
fn theory_roles_are_collected() {
    let th = load(
        "\\triggers {
           \\equality g; \\comparisons le, lt, ge, gt; \\arithmetic g, h, k, f;
           \\numerals z, a, m; \\digits d0, d1, d2, d3, d4, d5, d6, d7, d8, d9;
         }",
    )
    .unwrap_or_else(|e| panic!("{e}"));
    let op = |n: &str| th.ops_named(n)[0];
    let tr = &th.triggers;
    assert_eq!(tr.equality, [op("g")]);
    assert_eq!(tr.comparisons, [[op("le"), op("lt"), op("ge"), op("gt")]]);
    assert_eq!(tr.arithmetic, [[op("g"), op("h"), op("k"), op("f")]]);
    assert_eq!(tr.numerals, [[op("z"), op("a"), op("m")]]);
    assert_eq!(tr.digits.len(), 1);
    assert_eq!(tr.digits[0][9], op("d9"));
}

#[test]
fn malformed_declarations_are_rejected() {
    for (decls, msg) in [
        (
            "\\quantifiers all;",
            "names the universal and the existential quantifier",
        ),
        ("\\quantifiers f, exists;", "must be a quantifier"),
        ("\\truth tt;", "names true and false"),
        ("\\truth f, ff;", "must be a constant"),
        ("\\conjunction neg;", "must be binary"),
        ("\\negation conj;", "must be unary"),
        ("\\branches ite;", "needs the argument positions"),
        ("\\branches ite(3);", "has no argument 3"),
        ("\\branches ite(1, 1);", "lists argument 1 twice"),
        ("\\forbidden p(0);", "takes no argument positions here"),
        ("\\equality f;", "must be binary"),
        ("\\comparisons le, lt, ge;", "names `<=`, `<`, `>=` and `>`"),
        ("\\arithmetic g, h, k, g;", "must be unary"),
        ("\\numerals z, f, m;", "must be a constant"),
        ("\\digits d0, d1;", "names the digits 0 to 9"),
        (
            "\\forbidden p; \\forbidden p;",
            "the same trigger role twice",
        ),
    ] {
        let e = err(&format!("\\triggers {{ {decls} }}"));
        assert!(e.contains(msg), "{decls}: {e}");
    }
}

#[test]
fn std_triggers() {
    let th = Theory::load_text("R.dale", "\\theory R { \\use std::RFOL::*; }")
        .unwrap_or_else(|e| panic!("{e}"));
    let tr = &th.triggers;
    let names = |v: &[dale_logic::OpDeclId]| -> Vec<String> {
        v.iter()
            .map(|&o| th.name(th.sig.op_decl(o).name).to_string())
            .collect()
    };
    assert_eq!(names(&tr.universal), ["all"]);
    assert_eq!(names(&tr.existential), ["exists"]);
    assert_eq!(names(&tr.conjunction), ["and"]);
    assert_eq!(names(&tr.disjunction), ["or"]);
    assert_eq!(names(&tr.negation), ["not"]);
    assert_eq!(names(&tr.truth), ["true"]);
    assert_eq!(names(&tr.falsity), ["false"]);
    let mut forbidden = names(&tr.forbidden);
    forbidden.sort();
    assert_eq!(forbidden, ["eq", "geq", "gt", "leq", "lt"]);
    assert_eq!(tr.branches.len(), 1);
    assert_eq!(&*tr.branches[0].1, &[1, 2]);
    let mut eqs = names(&tr.equality);
    eqs.sort();
    assert_eq!(eqs, ["eq", "equiv"]);
    assert_eq!(names(&tr.comparisons[0]), ["leq", "lt", "geq", "gt"]);
    assert_eq!(names(&tr.arithmetic[0]), ["add", "sub", "mul", "neg"]);
    assert_eq!(names(&tr.numerals[0]), ["Z", "num", "negLit"]);
    assert_eq!(names(&tr.digits[0])[3], "_3");
}
