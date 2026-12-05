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
    a -> s; f(s) -> s; g(s, s) -> s;
  }
  \predicates { p(s); }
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
}
