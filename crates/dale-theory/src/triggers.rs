//! Lowering the `\triggers` blocks of all theories into one [`TriggerDecls`]: the roles operators
//! play in the selection of triggers for quantifier instantiation. The strategy reads only this
//! table, so no operator is known to it by name.
//!
//! ```text
//! \triggers {
//!   \quantifiers all, exists;      // the universal and the existential quantifier
//!   \conjunction and;              // splits a matrix into clauses
//!   \disjunction or;               // splits a clause into literals
//!   \negation not;                 // stripped from a literal
//!   \truth true, false;            // the formulas true and false
//!   \forbidden eq;                 // never a trigger
//!   \preferEnclosing seqGet(1);    // a trigger, and so is the term around it
//!   \branches ifThenElse(1, 2);    // a literal is read once per branch
//!   \opaque box;                   // never looked into
//!   \equality eq;                  // `t = t` holds
//!   \comparisons leq, lt, geq, gt; // <=, <, >=, > on integers
//!   \arithmetic add, sub, mul, neg; // the polynomial operators
//!   \numerals Z, num, negLit;      // number literal, end of digits, negative digits
//!   \digits _0, _1, _2, _3, _4, _5, _6, _7, _8, _9; // by value
//! }
//! ```
//!
//! The last five are what the strategy knows of the theories when it predicts the cost of an
//! instance (deciding literals) and, later, when it solves a trigger against a term.
//!
//! TODO (heaps, once there is a heap theory; KeY's `HeapArrayTheorySupport`):
//! * a verdict that depends on an argument, not only on the operator: a read of `created`
//!   (`select(_, _, created)`) is no trigger. That needs a pattern rather than a role;
//! * derived triggers: a read of a quantified variable matches over any heap (KeY replaces the
//!   heap by a metavariable). Since triggers are matched, a role marking an argument position as
//!   ignored when matching would do;
//! * direct instances: for a read at `arr(j)` with quantified `j`, the indices that stores into
//!   the same object write are instances of `j` (no trigger contains them).
//!
//! Every theory declares the roles of the operators it knows of, usually its own; the
//! declarations of all theories add up. An operator may have a role only once per role.

use dale_util::hash::FxMap;

use dale_logic::{OpDeclId, Signature};
use dale_syn::Parsed;
use dale_syn::ir::{DefId, DefKind, ItemKind, Path, Res, TriggerKind};

use crate::Diag;

/// The roles of operators in trigger selection, declared by the theories' `\triggers` blocks.
/// Each list holds operators in the order they were declared (theories in file order).
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct TriggerDecls {
    /// The first operator of each `\quantifiers` declaration.
    pub universal: Vec<OpDeclId>,
    /// The second operator of each `\quantifiers` declaration.
    pub existential: Vec<OpDeclId>,
    pub conjunction: Vec<OpDeclId>,
    pub disjunction: Vec<OpDeclId>,
    pub negation: Vec<OpDeclId>,
    /// The first operator of each `\truth` declaration.
    pub truth: Vec<OpDeclId>,
    /// The second operator of each `\truth` declaration.
    pub falsity: Vec<OpDeclId>,
    pub forbidden: Vec<OpDeclId>,
    /// With the argument positions it applies to; `None` for all of them.
    pub prefer_enclosing: Vec<(OpDeclId, Option<Box<[u32]>>)>,
    /// With the argument positions that are the branches.
    pub branches: Vec<(OpDeclId, Box<[u32]>)>,
    pub opaque: Vec<OpDeclId>,
    pub equality: Vec<OpDeclId>,
    /// `<=`, `<`, `>=`, `>`.
    pub comparisons: Vec<[OpDeclId; 4]>,
    /// `+`, `-`, `*`, unary `-`.
    pub arithmetic: Vec<[OpDeclId; 4]>,
    /// The number literal, the end of its digits, the negation of its digits.
    pub numerals: Vec<[OpDeclId; 3]>,
    /// The digits `0` to `9`.
    pub digits: Vec<[OpDeclId; 10]>,
}

impl TriggerDecls {
    /// Whether no theory declared anything.
    pub fn is_empty(&self) -> bool {
        *self == TriggerDecls::default()
    }
}

pub(crate) fn lower_triggers(
    parsed: &Parsed,
    sig: &Signature,
    ops: &FxMap<DefId, OpDeclId>,
) -> Result<TriggerDecls, Vec<Diag>> {
    let mut out = TriggerDecls::default();
    let mut diags = Vec::new();
    let map = parsed.map;
    let name = |p: &Path| {
        p.segments
            .iter()
            .map(|s| parsed.interner.get(s.ident.name))
            .collect::<Vec<_>>()
            .join("::")
    };
    for th in map.file.theories() {
        for id in th.items.iter() {
            let ItemKind::Triggers(decls) = map.items[id].kind else {
                continue;
            };
            for d in decls {
                // the operators, with their positions
                let mut found: Vec<(OpDeclId, Option<Box<[u32]>>)> = Vec::new();
                let mut ok = true;
                for o in d.ops {
                    let op = match o.path.res {
                        Res::Def(DefKind::Operator | DefKind::Fn | DefKind::Pred, def) => {
                            ops.get(&def).copied()
                        }
                        _ => None,
                    };
                    let Some(op) = op else {
                        // unresolved paths were reported by the front end
                        if o.path.res != Res::Err {
                            diags.push(Diag::new(
                                Some(o.path.span),
                                format!("`{}` is not an operator of the signature", name(&o.path)),
                            ));
                        }
                        ok = false;
                        continue;
                    };
                    let decl = sig.op_decl(op);
                    let arity = decl.args.len();
                    let what = |s: &str| format!("`{}` {s}", name(&o.path));
                    let mut bad = |msg: String| {
                        diags.push(Diag::new(Some(o.span), msg));
                        ok = false;
                    };
                    let positions = match (&o.args, d.kind) {
                        (None, TriggerKind::Branches) => {
                            bad(what("needs the argument positions of its branches"));
                            continue;
                        }
                        (Some(_), k)
                            if !matches!(
                                k,
                                TriggerKind::Branches | TriggerKind::PreferEnclosing
                            ) =>
                        {
                            bad(what("takes no argument positions here"));
                            continue;
                        }
                        (None, _) => None,
                        (Some(args), _) => {
                            let mut ps: Vec<u32> = Vec::with_capacity(args.len());
                            for &a in *args {
                                if a < 0 || a as usize >= arity {
                                    bad(what(&format!("has no argument {a} (arity {arity})")));
                                } else if ps.contains(&(a as u32)) {
                                    bad(what(&format!("lists argument {a} twice")));
                                } else {
                                    ps.push(a as u32);
                                }
                            }
                            Some(ps.into_boxed_slice())
                        }
                    };
                    // the arity the role needs, by position in the declaration
                    let k = d.ops.iter().position(|x| std::ptr::eq(x, o)).unwrap_or(0);
                    let want: Option<usize> = match d.kind {
                        TriggerKind::Quantifiers | TriggerKind::Negation | TriggerKind::Digits => {
                            Some(1)
                        }
                        TriggerKind::Conjunction
                        | TriggerKind::Disjunction
                        | TriggerKind::Equality
                        | TriggerKind::Comparisons => Some(2),
                        TriggerKind::Truth => Some(0),
                        TriggerKind::Arithmetic => Some(if k == 3 { 1 } else { 2 }),
                        TriggerKind::Numerals => Some(if k == 1 { 0 } else { 1 }),
                        _ => None,
                    };
                    let shape_ok = match d.kind {
                        TriggerKind::Quantifiers => arity == 1 && decl.bind.is_some(),
                        _ => want.is_none_or(|w| arity == w),
                    };
                    if !shape_ok {
                        let shape = match (d.kind, want) {
                            (TriggerKind::Quantifiers, _) => "a quantifier (one argument, binding)",
                            (_, Some(2)) => "binary",
                            (_, Some(1)) => "unary",
                            _ => "a constant",
                        };
                        bad(what(&format!("must be {shape} here")));
                        continue;
                    }
                    found.push((op, positions));
                }
                if !ok {
                    continue;
                }
                let fixed = match d.kind {
                    TriggerKind::Quantifiers => Some((
                        2,
                        "`\\quantifiers` names the universal and the existential quantifier",
                    )),
                    TriggerKind::Truth => Some((2, "`\\truth` names true and false")),
                    TriggerKind::Comparisons => {
                        Some((4, "`\\comparisons` names `<=`, `<`, `>=` and `>`"))
                    }
                    TriggerKind::Arithmetic => Some((
                        4,
                        "`\\arithmetic` names addition, subtraction, multiplication and negation",
                    )),
                    TriggerKind::Numerals => Some((
                        3,
                        "`\\numerals` names the number literal, the end of its digits and their negation",
                    )),
                    TriggerKind::Digits => Some((10, "`\\digits` names the digits 0 to 9")),
                    _ => None,
                };
                if let Some((n, which)) = fixed
                    && found.len() != n
                {
                    diags.push(Diag::new(Some(d.span), format!("{which}, in this order")));
                    continue;
                }
                let ids: Vec<OpDeclId> = found.iter().map(|(o, _)| *o).collect();
                let plain = |f: &[(OpDeclId, Option<Box<[u32]>>)]| -> Vec<OpDeclId> {
                    f.iter().map(|(o, _)| *o).collect()
                };
                match d.kind {
                    TriggerKind::Quantifiers => {
                        out.universal.push(found[0].0);
                        out.existential.push(found[1].0);
                    }
                    TriggerKind::Truth => {
                        out.truth.push(found[0].0);
                        out.falsity.push(found[1].0);
                    }
                    TriggerKind::Conjunction => out.conjunction.extend(plain(&found)),
                    TriggerKind::Disjunction => out.disjunction.extend(plain(&found)),
                    TriggerKind::Negation => out.negation.extend(plain(&found)),
                    TriggerKind::Forbidden => out.forbidden.extend(plain(&found)),
                    TriggerKind::Opaque => out.opaque.extend(plain(&found)),
                    TriggerKind::PreferEnclosing => out.prefer_enclosing.extend(found),
                    TriggerKind::Equality => out.equality.extend(ids),
                    TriggerKind::Comparisons => out.comparisons.push(ids.try_into().unwrap()),
                    TriggerKind::Arithmetic => out.arithmetic.push(ids.try_into().unwrap()),
                    TriggerKind::Numerals => out.numerals.push(ids.try_into().unwrap()),
                    TriggerKind::Digits => out.digits.push(ids.try_into().unwrap()),
                    TriggerKind::Branches => out.branches.extend(
                        found
                            .into_iter()
                            .map(|(o, p)| (o, p.expect("checked above"))),
                    ),
                }
            }
        }
    }
    // one role per operator and role
    let mut seen: FxMap<(u8, OpDeclId), ()> = FxMap::default();
    let lists: [(u8, Vec<OpDeclId>); 16] = [
        (0, out.universal.clone()),
        (1, out.existential.clone()),
        (2, out.conjunction.clone()),
        (3, out.disjunction.clone()),
        (4, out.negation.clone()),
        (5, out.truth.clone()),
        (6, out.falsity.clone()),
        (7, out.forbidden.clone()),
        (8, out.prefer_enclosing.iter().map(|(o, _)| *o).collect()),
        (9, out.branches.iter().map(|(o, _)| *o).collect()),
        (10, out.opaque.clone()),
        (11, out.equality.clone()),
        (12, out.comparisons.iter().flatten().copied().collect()),
        (13, out.arithmetic.iter().flatten().copied().collect()),
        (14, out.numerals.iter().flatten().copied().collect()),
        (15, out.digits.iter().flatten().copied().collect()),
    ];
    for (k, l) in lists {
        for o in l {
            if seen.insert((k, o), ()).is_some() {
                diags.push(Diag::new(
                    None,
                    format!(
                        "operator `{}` has the same trigger role twice",
                        parsed.interner.get(sig.op_decl(o).name)
                    ),
                ));
            }
        }
    }
    if diags.is_empty() {
        Ok(out)
    } else {
        Err(diags)
    }
}
