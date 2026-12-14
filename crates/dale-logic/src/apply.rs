//! Applying a rule to a goal: from a match to the new goals.
//!
//! [`apply_rule`] takes a rule, the sequent it matched and the [`Bindings`] of the match, and
//! builds one new sequent per goal template: the found term or formula is replaced, formulas are
//! added. It returns them as [`Branch`]es together with the [`Application`] record, ready for
//! [`ProofTree::apply`](crate::ProofTree::apply).
//!
//! Binders: a schema variable matched `d0` pattern binders deep and used `d1` binders deep in a
//! template is shifted by `d1 - d0` (lifted if it moves into binders, lowered if it moves out).
//! That is only meaningful if the term does not mention the variables of those pattern binders;
//! otherwise the application fails with [`ApplyError::CapturesBinder`]. Rules state this with
//! [`Cond::NoFreeVar`](crate::Cond::NoFreeVar), which makes the match fail before.
//!
//! Rules without `\find` apply to the goal as a whole: no position, only added formulas. Their
//! free schema variables (and those of any rule, [`Rule::free_svs`]) must have been set in the
//! bindings ([`Bindings::set`]); an unset one is [`ApplyError::UnboundSv`].
//!
//! Skolem constants: a rule's Skolem schema variables ([`Rule::skolem_svs`]) are instantiated
//! here, not by matching, with the constants `skolem<S>(d, k)` ([`SkolemId`]): `d` is the depth
//! of the proof node the rule is applied to, `k` the number of the schema variable. The constant
//! is fresh on the branch because depths grow along it and one rule is applied per node, and it is
//! the same whichever worker applies the rule. Such rules need [`apply_rule_at`]. The constants
//! are closed, so a rule with a term `\find` and Skolem schema variables only matches closed
//! terms (a term that mentions the variable of a quantifier around it would need a Skolem
//! *function*); applying it elsewhere is [`ApplyError::SkolemDependsOnBinder`]. Whether a rule
//! is sound is still up to its author: as in KeY, skolemization belongs in sequent `\find`
//! rules, or in rules that only `\add` a definition.
//!
//! Substitutions: every `subst(t, b)` node of a template ([`OpKind::Subst`]) is evaluated as it
//! is built ([`TermPool::eval_subst`]), so a rule's result holds `b[t]`, not the substitution
//! (as in KeY). A rule like `apply_subst { \find(subst(t, b)) \replacewith(subst(t, b)) }`
//! thereby evaluates substitutions that a problem contains.
//!
//! Exchanges of bound variables: every `swap(i, j, b)` node ([`OpKind::SwapBound`]) is evaluated
//! the same way ([`TermPool::eval_swap`]): `swapQuantifiersAll { \find(all<S>(all<T>(phi)))
//! \replacewith(all<T>(all<S>(swap(0, 1, phi)))) }` builds `phi` with its two innermost bound
//! variables exchanged.
//!
//! Literal operations: every node of an evaluated operator ([`OpKind::Eval`], KeY's `#add`,
//! `#less`, ...) is replaced by its value as it is built ([`TermPool::eval_op`]). The matcher only
//! accepts matches for which all of them can be evaluated, so applying never fails on them.
//!
//! TODO: `\new` program variables, other meta operations (`#typeof`, ...), `\addrules`, update
//! handling.

use crate::error::LogicError;
use crate::ids::{SortIdx, TermIdx};
use crate::index::RuleId;
use crate::matcher::Bindings;
use crate::numeral::{EvalOp, Value};
use crate::pattern::{Find, GenTmpl, Replace, Rule, SortReq, SvId, SvKind, TmplId, TmplNode};
use crate::pool::TermPool;
use crate::pos::{PosInOccurrence, PosInTerm, SortCheck};
use crate::proof::{Application, Branch};
use crate::sequent::{Sequent, SequentError, Side, SideEdit};
use crate::sig::{OpKind, SkolemId, SortPat, binds_arg};
use num_bigint::BigInt;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ApplyError {
    /// Building a term failed.
    Term(LogicError),
    /// A new sequent is not valid, e.g. an added formula is not closed.
    Sequent(SequentError),
    /// A template uses a schema variable the match did not bind.
    UnboundSv(SvId),
    UnboundSlot(u32),
    /// A term that mentions the variable of a pattern binder is used at a different binder depth.
    CapturesBinder(SvId),
    /// The rule has a term `\find`, but no position was given.
    MissingFindPosition,
    /// The bindings do not come from a match of this rule.
    BadMatch,
    /// The rule has Skolem schema variables, which need the node depth: use [`apply_rule_at`].
    NoDepth,
    /// A rule with Skolem schema variables and a term `\find` at a term that mentions variables
    /// of binders around it. Matching never offers this (see the module docs).
    SkolemDependsOnBinder,
}

impl From<LogicError> for ApplyError {
    fn from(e: LogicError) -> Self {
        ApplyError::Term(e)
    }
}

impl From<SequentError> for ApplyError {
    fn from(e: SequentError) -> Self {
        ApplyError::Sequent(e)
    }
}

/// The result of a rule application.
#[derive(Debug)]
pub struct Applied {
    pub app: Application,
    /// One per goal template; empty if the rule closes the goal.
    pub branches: Vec<Branch>,
}

/// Applies `rule` (number `id` in the caller's rule list) to `seq`, which the match `b` was found
/// in. For a term `\find`, `find` is the position of the matched term in `seq`; for a sequent
/// `\find` or none it is not needed (the match knows the formulas). New terms are built in `pool`;
/// `checks` says whether their sorts are verified again (rules are checked when loaded).
///
/// Rules with Skolem schema variables fail with [`ApplyError::NoDepth`]; apply them with
/// [`apply_rule_at`].
pub fn apply_rule(
    pool: &mut TermPool,
    rule: &Rule,
    id: RuleId,
    seq: &Sequent,
    find: Option<&PosInOccurrence>,
    b: &Bindings,
    checks: SortCheck,
) -> Result<Applied, ApplyError> {
    if !rule.skolem_svs().is_empty() {
        return Err(ApplyError::NoDepth);
    }
    apply(pool, rule, id, seq, find, b, checks)
}

/// [`apply_rule`] for a sequent at proof depth `depth` (distance of its node from the root of the
/// whole proof): the Skolem schema variables are instantiated with fresh constants
/// `skolem<S>(depth, k)` (see the module docs), recorded in the instantiation of the
/// [`Application`].
#[allow(clippy::too_many_arguments)]
pub fn apply_rule_at(
    pool: &mut TermPool,
    rule: &Rule,
    id: RuleId,
    seq: &Sequent,
    find: Option<&PosInOccurrence>,
    b: &Bindings,
    depth: u64,
    checks: SortCheck,
) -> Result<Applied, ApplyError> {
    if rule.skolem_svs().is_empty() {
        return apply(pool, rule, id, seq, find, b, checks);
    }
    if let (Find::Term(_), Some(at)) = (rule.find(), find) {
        let t = at.sub_term(pool, seq).ok_or(LogicError::BadPosition)?;
        if !pool[t].is_closed() {
            return Err(ApplyError::SkolemDependsOnBinder);
        }
    }
    let mut b = b.clone();
    for (k, &sv) in rule.skolem_svs().iter().enumerate() {
        let d = rule.sv(sv);
        let SvKind::Skolem { definitional } = d.kind else {
            unreachable!("skolem_svs lists Skolem schema variables only")
        };
        let sort = match d.sort {
            SortReq::Sub(s) => s,
            SortReq::Slot(i) => b.slot(i).ok_or(ApplyError::UnboundSlot(i))?,
            SortReq::Pat(i) => inst_sort_pat(pool, &b, rule.sort_pat(i))?,
            SortReq::Any => unreachable!("rejected by RuleBuilder::finish"),
        };
        let skolem = SkolemId {
            definitional,
            depth,
            index: k as u64,
        };
        b.put_skolem(sv, pool.mk_skolem(sort, skolem)?);
    }
    apply(pool, rule, id, seq, find, &b, checks)
}

/// The sort `p` with its slots ([`SortPat::Param`]) replaced by their bindings.
fn inst_sort_pat(pool: &mut TermPool, b: &Bindings, p: &SortPat) -> Result<SortIdx, ApplyError> {
    match p {
        SortPat::Param(i) => b.slot(*i).ok_or(ApplyError::UnboundSlot(*i)),
        SortPat::Inst { decl, args } => {
            let mut a = Vec::with_capacity(args.len());
            for x in args {
                a.push(inst_sort_pat(pool, b, x)?);
            }
            Ok(pool.mk_sort(*decl, &a)?)
        }
    }
}

fn apply(
    pool: &mut TermPool,
    rule: &Rule,
    id: RuleId,
    seq: &Sequent,
    find: Option<&PosInOccurrence>,
    b: &Bindings,
    checks: SortCheck,
) -> Result<Applied, ApplyError> {
    let top =
        |&(side, index): &(Side, u32)| PosInOccurrence::new(side, index as usize, PosInTerm::top());
    let (find_pos, n_find): (Vec<PosInOccurrence>, usize) = match rule.find() {
        Find::Term(_) => (
            vec![find.ok_or(ApplyError::MissingFindPosition)?.clone()],
            0,
        ),
        Find::Sequent { ante, succ } => {
            let n = ante.is_some() as usize + succ.is_some() as usize;
            let m = b.matched().get(..n).ok_or(ApplyError::BadMatch)?;
            (m.iter().map(top).collect(), n)
        }
        Find::None => (Vec::new(), 0),
    };
    let assumes: Box<[PosInOccurrence]> = b
        .matched()
        .get(n_find..)
        .ok_or(ApplyError::BadMatch)?
        .iter()
        .map(top)
        .collect();
    let mut branches = Vec::with_capacity(rule.goals().len());
    for g in rule.goals() {
        // what replaces the find, per side (`[antecedent, succedent]`)
        let mut replaced: [Option<(usize, Insts)>; 2] = [None, None];
        match &g.replace {
            Replace::Nothing => {}
            Replace::Term(t) => {
                let new = inst(pool, rule, b, *t, 0, checks)?;
                let at = &find_pos[0];
                let f = seq
                    .get(at.side, at.index)
                    .ok_or(SequentError::IndexOutOfRange {
                        side: at.side,
                        index: at.index,
                    })?;
                let nf = pool
                    .replace_at(f, at.term_pos.as_slice(), new, checks)
                    .map_err(SequentError::from)?;
                replaced[side_index(at.side)] = Some((at.index, Insts::One(nf)));
            }
            Replace::Sequent { ante, succ } => {
                let Find::Sequent {
                    ante: fa, succ: fs, ..
                } = rule.find()
                else {
                    return Err(ApplyError::BadMatch);
                };
                let mut parts = find_pos.iter();
                for (has, side, list) in [
                    (fa.is_some(), Side::Antecedent, ante),
                    (fs.is_some(), Side::Succedent, succ),
                ] {
                    if !has {
                        continue;
                    }
                    let at = parts.next().ok_or(ApplyError::BadMatch)?;
                    let new = inst_all(pool, rule, b, list, checks)?;
                    replaced[side_index(side)] = Some((at.index, new));
                }
            }
        }
        let ante = inst_all(pool, rule, b, &g.add_ante, checks)?;
        let succ = inst_all(pool, rule, b, &g.add_succ, checks)?;
        let e = seq.edit(
            pool,
            [
                side_edit(&replaced[0], &ante),
                side_edit(&replaced[1], &succ),
            ],
        )?;
        branches.push(Branch {
            label: g.label,
            sequent: e.sequent,
            new_formulas: Some(e.new),
        });
    }
    Ok(Applied {
        app: Application {
            rule: id,
            find: find_pos.into(),
            assumes,
            inst: b.instantiation(),
        },
        branches,
    })
}

/// Instantiated templates. Most lists have at most one entry, which then needs no allocation.
enum Insts {
    One(TermIdx),
    Many(Vec<TermIdx>),
}

impl Insts {
    fn as_slice(&self) -> &[TermIdx] {
        match self {
            Insts::One(t) => std::slice::from_ref(t),
            Insts::Many(v) => v,
        }
    }
}

fn inst_all(
    pool: &mut TermPool,
    rule: &Rule,
    b: &Bindings,
    ts: &[TmplId],
    checks: SortCheck,
) -> Result<Insts, ApplyError> {
    if let [t] = ts {
        return Ok(Insts::One(inst(pool, rule, b, *t, 0, checks)?));
    }
    ts.iter()
        .map(|&t| inst(pool, rule, b, t, 0, checks))
        .collect::<Result<_, _>>()
        .map(Insts::Many)
}

/// Builds the term of a template node below `depth` binders of the template.
fn inst(
    pool: &mut TermPool,
    rule: &Rule,
    b: &Bindings,
    t: TmplId,
    depth: u32,
    checks: SortCheck,
) -> Result<TermIdx, ApplyError> {
    match rule.tmpl(t) {
        TmplNode::Ground(g) => Ok(*g),
        TmplNode::Sv(sv) => {
            let (term, d0) = b.get_at_depth(*sv).ok_or(ApplyError::UnboundSv(*sv))?;
            if d0 == depth {
                Ok(term)
            } else if pool[term].may_have_free_below(d0) {
                Err(ApplyError::CapturesBinder(*sv))
            } else if depth > d0 {
                Ok(pool.lift(term, depth - d0)?)
            } else {
                Ok(pool.lower(term, d0 - depth)?)
            }
        }
        TmplNode::App {
            decl,
            gens,
            meta,
            args,
            bind_mask,
        } => {
            // the arguments; up to `SMALL` of them on the stack
            const SMALL: usize = 4;
            let mut small = [TermIdx::from_u32(0); SMALL];
            let mut large = Vec::new();
            for (i, &x) in args.iter().enumerate() {
                let d = depth + binds_arg(*bind_mask, i) as u32;
                let t = inst(pool, rule, b, x, d, checks)?;
                if args.len() <= SMALL {
                    small[i] = t;
                } else {
                    large.push(t);
                }
            }
            let a: &[TermIdx] = if args.len() <= SMALL {
                &small[..args.len()]
            } else {
                &large
            };
            if gens.iter().any(|g| matches!(g, GenTmpl::Infer)) {
                let t = pool.mk_inferred(*decl, meta, a)?;
                let t = pool.eval_swap(t)?;
                let t = pool.eval_subst(t)?;
                return Ok(pool.eval_op(t)?);
            }
            let mut ga = Vec::with_capacity(gens.len());
            for g in gens.iter() {
                ga.push(match g {
                    GenTmpl::Exact(x) => *x,
                    GenTmpl::Slot(i) => b.slot(*i).ok_or(ApplyError::UnboundSlot(*i))?,
                    GenTmpl::Infer => unreachable!(),
                });
            }
            let op = pool.mk_op(*decl, &ga, meta)?;
            let t = match checks {
                SortCheck::Enforce => pool.mk(op, a)?,
                SortCheck::Skip => pool.mk_unchecked(op, a),
            };
            // `subst(t, b)`, `swap(i, j, b)` and `\eval` operators are evaluated (see
            // `TermPool::eval_subst`, `TermPool::eval_swap` and `TermPool::eval_op`)
            let t = pool.eval_swap(t)?;
            let t = pool.eval_subst(t)?;
            Ok(pool.eval_op(t)?)
        }
    }
}

/// Whether instantiating the template `t` of `rule` with `b` gives `term`, without building
/// anything (so it works on a shared pool). Used by strategies, e.g. to rule out rewrites of a
/// term to itself.
///
/// It answers `false` where building the instance would fail or where the instance cannot be
/// compared without building it: a schema variable that has to be shifted (its term mentions
/// variables bound outside it) is taken to differ. Inferred generic arguments are taken to agree
/// when the operator and the arguments do.
pub fn instance_is(pool: &TermPool, rule: &Rule, b: &Bindings, t: TmplId, term: TermIdx) -> bool {
    instance_is_at(pool, rule, b, t, 0, term)
}

fn instance_is_at(
    pool: &TermPool,
    rule: &Rule,
    b: &Bindings,
    t: TmplId,
    depth: u32,
    term: TermIdx,
) -> bool {
    match rule.tmpl(t) {
        TmplNode::Ground(g) => *g == term,
        TmplNode::Sv(sv) => match b.get_at_depth(*sv) {
            Some((x, d0)) => (d0 == depth || pool[x].is_closed()) && x == term,
            None => false,
        },
        TmplNode::App {
            decl,
            gens,
            meta,
            args,
            bind_mask,
        } => {
            // a substitution is evaluated when built: not comparable without building it
            match pool.signature().op_decl(*decl).kind {
                OpKind::Subst | OpKind::SwapBound => return false,
                // a monomial operator: not comparable without building it
                OpKind::Eval(e) if e.is_monomial() => return false,
                // an evaluated operator: compare its value
                OpKind::Eval(_) => {
                    return tmpl_value(pool, rule, b, t).is_some_and(|v| match v {
                        Value::Int(i) => pool.literal_value(term) == Some(i),
                        Value::Bool(x) => pool
                            .signature()
                            .numerals()
                            .and_then(|n| n.truth)
                            .is_some_and(|tf| pool[pool.op_of(term)].decl() == tf[usize::from(!x)]),
                    });
                }
                _ => {}
            }
            let op = &pool[pool.op_of(term)];
            if op.decl() != *decl || op.meta() != &meta[..] || op.arity() != args.len() {
                return false;
            }
            if !gens.iter().any(|g| matches!(g, GenTmpl::Infer)) {
                for (g, have) in gens.iter().zip(op.generics()) {
                    let want = match g {
                        GenTmpl::Exact(x) => Some(*x),
                        GenTmpl::Slot(i) => b.slot(*i),
                        GenTmpl::Infer => unreachable!(),
                    };
                    if want != Some(*have) {
                        return false;
                    }
                }
            }
            let subs = pool.subs_of(term);
            args.iter().enumerate().all(|(i, &x)| {
                let d = depth + binds_arg(*bind_mask, i) as u32;
                instance_is_at(pool, rule, b, x, d, subs[i])
            })
        }
    }
}

/// The value of the template `t` of an evaluated operator ([`OpKind::Eval`]) for the match `b`,
/// computed without building anything; `None` if it cannot be evaluated (see
/// [`TermPool::eval_op`]). Applying a rule evaluates such templates, so the matcher only accepts
/// matches for which this is `Some` for all of them.
pub(crate) fn tmpl_value(pool: &TermPool, rule: &Rule, b: &Bindings, t: TmplId) -> Option<Value> {
    let TmplNode::App { decl, args, .. } = rule.tmpl(t) else {
        return None;
    };
    let OpKind::Eval(e) = pool.signature().op_decl(*decl).kind else {
        return None;
    };
    let [x, y] = &args[..] else { return None };
    e.apply(&tmpl_int(pool, rule, b, *x)?, &tmpl_int(pool, rule, b, *y)?)
}

/// Whether the template `t` of an evaluated operator can be evaluated for the match `b` (see
/// [`tmpl_value`]); the matcher only accepts matches for which this holds for all of them.
pub(crate) fn tmpl_evaluable(pool: &TermPool, rule: &Rule, b: &Bindings, t: TmplId) -> bool {
    let TmplNode::App { decl, args, .. } = rule.tmpl(t) else {
        return false;
    };
    match pool.signature().op_decl(*decl).kind {
        // any terms are monomials, so dividing them only needs the multiplication
        OpKind::Eval(EvalOp::DivideMonomials) => {
            pool.signature().numerals().is_some_and(|n| n.mul.is_some())
        }
        OpKind::Eval(EvalOp::DivideLcrMonomials) => {
            pool.signature().numerals().is_some_and(|n| n.mul.is_some())
                && args
                    .iter()
                    .all(|&a| tmpl_coeff(pool, rule, b, a).is_some_and(|c| c != BigInt::ZERO))
        }
        OpKind::Eval(_) => tmpl_value(pool, rule, b, t).is_some(),
        _ => false,
    }
}

/// The coefficient of the monomial the template `t` builds (see [`TermPool::monomial`]), if it
/// can be told without building it.
fn tmpl_coeff(pool: &TermPool, rule: &Rule, b: &Bindings, t: TmplId) -> Option<BigInt> {
    let n = pool.signature().numerals()?;
    match rule.tmpl(t) {
        TmplNode::Ground(g) => Some(pool.monomial(*g)?.coeff),
        TmplNode::Sv(sv) => Some(pool.monomial(b.get(*sv)?)?.coeff),
        TmplNode::App { decl, args, .. } => {
            if Some(*decl) == n.mul {
                let mut c = BigInt::from(1);
                for &a in args.iter() {
                    c *= tmpl_coeff(pool, rule, b, a)?;
                }
                Some(c)
            } else if *decl == n.lit {
                tmpl_int(pool, rule, b, t)
            } else {
                match pool.signature().op_decl(*decl).kind {
                    // the coefficient of a quotient is only known once it is built
                    OpKind::Eval(e) if e.is_monomial() => None,
                    OpKind::Eval(_) => tmpl_int(pool, rule, b, t),
                    // a factor of its own
                    _ => Some(BigInt::from(1)),
                }
            }
        }
    }
}

/// The number the template `t` builds, if it builds a literal.
fn tmpl_int(pool: &TermPool, rule: &Rule, b: &Bindings, t: TmplId) -> Option<BigInt> {
    match rule.tmpl(t) {
        TmplNode::Ground(g) => pool.literal_value(*g),
        TmplNode::Sv(sv) => pool.literal_value(b.get(*sv)?),
        TmplNode::App { decl, args, .. } => {
            if pool.signature().numerals()?.lit == *decl {
                tmpl_digits(pool, rule, b, *args.first()?, false)
            } else {
                match tmpl_value(pool, rule, b, t)? {
                    Value::Int(i) => Some(i),
                    Value::Bool(_) => None,
                }
            }
        }
    }
}

/// The value of the digits the template `t` builds (`under_digit`: below a digit, where no
/// negation may be).
fn tmpl_digits(
    pool: &TermPool,
    rule: &Rule,
    b: &Bindings,
    t: TmplId,
    under_digit: bool,
) -> Option<BigInt> {
    let n = *pool.signature().numerals()?;
    let term_digits = |x: TermIdx| {
        if under_digit && pool[pool.op_of(x)].decl() == n.neg {
            None
        } else {
            pool.digits_value(x)
        }
    };
    match rule.tmpl(t) {
        TmplNode::Ground(g) => term_digits(*g),
        TmplNode::Sv(sv) => term_digits(b.get(*sv)?),
        TmplNode::App { decl, args, .. } => {
            if *decl == n.end {
                Some(BigInt::ZERO)
            } else if *decl == n.neg {
                if under_digit {
                    return None;
                }
                Some(-tmpl_digits(pool, rule, b, *args.first()?, false)?)
            } else {
                let d = n.digits.iter().position(|x| x == decl)?;
                Some(tmpl_digits(pool, rule, b, *args.first()?, true)? * 10u32 + d as u32)
            }
        }
    }
}

fn side_index(side: Side) -> usize {
    match side {
        Side::Antecedent => 0,
        Side::Succedent => 1,
    }
}

fn side_edit<'a>(replaced: &'a Option<(usize, Insts)>, add: &'a Insts) -> SideEdit<'a> {
    SideEdit {
        replace: replaced.as_ref().map(|(i, v)| (*i, v.as_slice())),
        add: add.as_slice(),
    }
}
