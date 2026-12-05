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
//! }
//! ```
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
                    let shape_ok = match d.kind {
                        TriggerKind::Quantifiers => arity == 1 && decl.bind.is_some(),
                        TriggerKind::Conjunction | TriggerKind::Disjunction => arity == 2,
                        TriggerKind::Negation => arity == 1,
                        TriggerKind::Truth => arity == 0,
                        _ => true,
                    };
                    if !shape_ok {
                        let shape = match d.kind {
                            TriggerKind::Quantifiers => "a quantifier (one argument, binding)",
                            TriggerKind::Conjunction | TriggerKind::Disjunction => "binary",
                            TriggerKind::Negation => "unary",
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
                let pairs = matches!(d.kind, TriggerKind::Quantifiers | TriggerKind::Truth);
                if pairs && found.len() != 2 {
                    let which = if d.kind == TriggerKind::Truth {
                        "`\\truth` names true and false"
                    } else {
                        "`\\quantifiers` names the universal and the existential quantifier"
                    };
                    diags.push(Diag::new(Some(d.span), format!("{which}, in this order")));
                    continue;
                }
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
    let lists: [(u8, Vec<OpDeclId>); 11] = [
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
