//! The compiled form of cost expressions and its evaluator.
//!
//! [`CExpr`] is a cost expression of one rule: parameters, `const`s and `fn`s of the theory are
//! already substituted, and what is known per rule (the number of goals, the kind of `\find`, ...)
//! is folded in (see the `compiled` module). What is left reads one candidate: its find term and
//! formula, its `\assumes` formulas and its bindings.
//!
//! # Values
//!
//! Integers, floats and costs mix as in the checker: an integer is usable as a cost or a float.
//! Arithmetic on two integers stays integral; with a float it is a float; with a cost it is a
//! cost (a float is truncated towards zero, as in KeY). For costs, `top` absorbs `+`, `top - x` is
//! `top`, `top * 0` is 0 and `top * k` is `top` for `k > 0`; `x - top`, `top * k` for `k < 0` and
//! `-top` are errors. In comparisons `top` is greater than every finite value.
//!
//! An error ([`Val::Err`], e.g. `sub(t, 5)` of a binary term, or `find` of a rule without
//! `\find`) spreads to the whole expression; the candidate's cost is then `top`.

use dale_logic::{
    Bindings, Find, OpDeclId, PosInTerm, Replace, Rule, Side, SvId, TermIdx, TermPool, instance_is,
};
use dale_syn::ir::BinOp;
use smallvec::SmallVec;

use crate::cost::{Cost, CostCtx};

/// A value of the cost language.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum Val {
    Cost(Cost),
    Int(i64),
    Float(f64),
    Bool(bool),
    Term(TermIdx),
    Op(OpDeclId),
    Err,
}

/// The builtins that read the candidate (the others are folded when compiling).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum B {
    /// `find`: the found term (for a sequent find: the found formula).
    Find,
    /// `find_formula`: the sequent formula the find is in.
    FindFormula,
    /// `assumes(i)`: the formula the `i`-th `\assumes` pattern matched (from 0).
    Assumes,
    /// `sub(t, i)`: the `i`-th argument of `t` (from 0).
    Sub,
    /// `inst(t)`: what a schema variable matched; other terms unchanged.
    Inst,
    /// `is_instantiated(x)`.
    IsInstantiated,
    DiffReplacewith,
    DiffAssumes,
    FindDepth,
    FindAtTop,
    FindInAntec,
    /// `contains(a, b)`: `b` is a subterm of `a` (or `a` itself).
    Contains,
    Eq,
    IsAtom,
    IsLiteral,
    /// `has_op(t, op)`: the top operator of `t` is (an instance of) `op`.
    HasOp,
    Scale,
    Min,
    Max,
    Abs,
    /// `directly_below_op_at_idx(op, i)`: the find term is argument `i` of an `op` term (any
    /// argument for `i = -1`).
    DirectlyBelow,
    NotBelowQuantifier,
    BelowBinder,
    CountMaxDPath,
}

/// The generators of `sum`, `any` and `all`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Gen {
    /// `sub_terms(t)`: the arguments of `t`, from the first.
    SubTerms,
    /// `super_terms(find)`: the terms above the find term, from its parent up to the formula.
    SuperTerms,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Fold {
    Sum,
    Any,
    All,
}

/// A compiled cost expression.
#[derive(Clone, Debug)]
pub(crate) enum CExpr {
    Lit(Val),
    /// A `let`, binder or parameter value, by slot.
    Local(u32),
    /// What a schema variable of the rule matched.
    Sv(SvId),
    Call(B, Box<[CExpr]>),
    /// A builtin that the evaluator does not support (yet). A rule whose cost still contains one
    /// after folding is not automatic.
    Unsupported(String),
    Neg(Box<CExpr>),
    Not(Box<CExpr>),
    Bin(BinOp, Box<CExpr>, Box<CExpr>),
    If(Box<CExpr>, Box<CExpr>, Box<CExpr>),
    Let(u32, Box<CExpr>, Box<CExpr>),
    Fold {
        kind: Fold,
        slot: u32,
        generator: Gen,
        /// The argument of the generator (`Lit(Err)` for [`Gen::SuperTerms`]).
        arg: Box<CExpr>,
        body: Box<CExpr>,
    },
}

impl CExpr {
    pub(crate) fn as_lit(&self) -> Option<Val> {
        match self {
            CExpr::Lit(v) => Some(*v),
            _ => None,
        }
    }

    /// The names of the unsupported builtins in `self`.
    pub(crate) fn unsupported(&self, out: &mut Vec<String>) {
        match self {
            CExpr::Lit(_) | CExpr::Local(_) | CExpr::Sv(_) => {}
            CExpr::Unsupported(n) => {
                if !out.contains(n) {
                    out.push(n.clone())
                }
            }
            CExpr::Call(_, args) => args.iter().for_each(|a| a.unsupported(out)),
            CExpr::Neg(x) | CExpr::Not(x) => x.unsupported(out),
            CExpr::Bin(_, a, b) | CExpr::Let(_, a, b) => {
                a.unsupported(out);
                b.unsupported(out);
            }
            CExpr::If(c, a, b) => {
                c.unsupported(out);
                a.unsupported(out);
                b.unsupported(out);
            }
            CExpr::Fold { arg, body, .. } => {
                arg.unsupported(out);
                body.unsupported(out);
            }
        }
    }
}

// ---------------------------------------------------------------------------------------------
// Arithmetic
// ---------------------------------------------------------------------------------------------

/// A finite cost (clamped below `top`).
pub(crate) fn finite(i: i64) -> Cost {
    Cost(i.min(i64::MAX - 1))
}

pub(crate) fn to_cost(v: Val) -> Option<Cost> {
    match v {
        Val::Cost(c) => Some(c),
        Val::Int(i) => Some(finite(i)),
        Val::Float(f) => Some(finite(f as i64)),
        _ => None,
    }
}

fn to_f64(v: Val) -> Option<f64> {
    match v {
        Val::Cost(c) if c.is_top() => Some(f64::INFINITY),
        Val::Cost(c) => Some(c.0 as f64),
        Val::Int(i) => Some(i as f64),
        Val::Float(f) => Some(f),
        _ => None,
    }
}

/// `+`, `-`, `*`.
pub(crate) fn arith(op: BinOp, a: Val, b: Val) -> Val {
    match (a, b) {
        (Val::Int(x), Val::Int(y)) => Val::Int(match op {
            BinOp::Add => x.saturating_add(y),
            BinOp::Sub => x.saturating_sub(y),
            BinOp::Mul => x.saturating_mul(y),
            _ => return Val::Err,
        }),
        (Val::Cost(_), _) | (_, Val::Cost(_)) => {
            let (Some(x), Some(y)) = (to_cost(a), to_cost(b)) else {
                return Val::Err;
            };
            cost_arith(op, x, y).map_or(Val::Err, Val::Cost)
        }
        _ => {
            let (Some(x), Some(y)) = (to_f64(a), to_f64(b)) else {
                return Val::Err;
            };
            Val::Float(match op {
                BinOp::Add => x + y,
                BinOp::Sub => x - y,
                BinOp::Mul => x * y,
                _ => return Val::Err,
            })
        }
    }
}

fn cost_arith(op: BinOp, x: Cost, y: Cost) -> Option<Cost> {
    match op {
        BinOp::Add => Some(x + y),
        BinOp::Sub => match (x.is_top(), y.is_top()) {
            (_, true) => None,
            (true, false) => Some(Cost::TOP),
            (false, false) => Some(finite(x.0.saturating_sub(y.0))),
        },
        BinOp::Mul => {
            let top_times = |k: i64| match k.signum() {
                0 => Some(Cost::ZERO),
                1 => Some(Cost::TOP),
                _ => None,
            };
            match (x.is_top(), y.is_top()) {
                (true, true) => Some(Cost::TOP),
                (true, false) => top_times(y.0),
                (false, true) => top_times(x.0),
                (false, false) => Some(finite(x.0.saturating_mul(y.0))),
            }
        }
        _ => None,
    }
}

fn neg(v: Val) -> Val {
    match v {
        Val::Int(i) => Val::Int(i.saturating_neg()),
        Val::Float(f) => Val::Float(-f),
        Val::Cost(c) if !c.is_top() => Val::Cost(finite(c.0.saturating_neg())),
        _ => Val::Err,
    }
}

/// `<`, `<=`, `>=`, `>`, `==`, `!=`.
pub(crate) fn compare(op: BinOp, a: Val, b: Val) -> Val {
    use std::cmp::Ordering;
    let ord = match (a, b) {
        (Val::Bool(x), Val::Bool(y)) => Some(x.cmp(&y)),
        (Val::Op(_), Val::Op(_)) | (Val::Term(_), Val::Term(_)) => {
            // only equality is defined for these
            return match op {
                BinOp::Eq => Val::Bool(a == b),
                BinOp::Ne => Val::Bool(a != b),
                _ => Val::Err,
            };
        }
        (Val::Float(_), _) | (_, Val::Float(_)) => match (to_f64(a), to_f64(b)) {
            (Some(x), Some(y)) => x.partial_cmp(&y),
            _ => None,
        },
        // integers and costs: `top` is `i64::MAX`, above every finite cost
        _ => match (to_cost(a), to_cost(b)) {
            (Some(x), Some(y)) => Some(x.cmp(&y)),
            _ => None,
        },
    };
    let Some(o) = ord else {
        return Val::Err;
    };
    Val::Bool(match op {
        BinOp::Lt => o == Ordering::Less,
        BinOp::Le => o != Ordering::Greater,
        BinOp::Ge => o != Ordering::Less,
        BinOp::Gt => o == Ordering::Greater,
        BinOp::Eq => o == Ordering::Equal,
        BinOp::Ne => o != Ordering::Equal,
        _ => return Val::Err,
    })
}

/// `scale`, `min`, `max`, `abs`.
pub(crate) fn cost_fn(b: B, args: &[Val]) -> Val {
    let c = |i: usize| args.get(i).copied().and_then(to_cost);
    let r = match b {
        B::Scale => {
            let (Some(x), Some(f)) = (c(0), args.get(1).copied().and_then(to_f64)) else {
                return Val::Err;
            };
            if x.is_top() {
                if f == 0.0 {
                    Some(Cost::ZERO)
                } else if f > 0.0 {
                    Some(Cost::TOP)
                } else {
                    None
                }
            } else {
                // `as` truncates towards zero (and saturates), like KeY's `(long) (coeff * v)`
                Some(finite((f * x.0 as f64) as i64))
            }
        }
        B::Min => c(0).zip(c(1)).map(|(x, y)| x.min(y)),
        B::Max => c(0).zip(c(1)).map(|(x, y)| x.max(y)),
        B::Abs => c(0).map(|x| {
            if x.is_top() {
                x
            } else {
                finite(x.0.saturating_abs())
            }
        }),
        _ => None,
    };
    r.map_or(Val::Err, Val::Cost)
}

/// Unary and binary operators on values.
pub(crate) fn unary_not(v: Val) -> Val {
    match v {
        Val::Bool(b) => Val::Bool(!b),
        _ => Val::Err,
    }
}

pub(crate) fn unary_neg(v: Val) -> Val {
    neg(v)
}

pub(crate) fn binary(op: BinOp, a: Val, b: Val) -> Val {
    match op {
        BinOp::Add | BinOp::Sub | BinOp::Mul => arith(op, a, b),
        BinOp::And | BinOp::Or => match (a, b) {
            (Val::Bool(x), Val::Bool(y)) => {
                Val::Bool(if op == BinOp::And { x && y } else { x || y })
            }
            _ => Val::Err,
        },
        _ => compare(op, a, b),
    }
}

// ---------------------------------------------------------------------------------------------
// The logic: which operators are the connectives
// ---------------------------------------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Conn {
    True,
    False,
    Not,
    And,
    Or,
    Imp,
    Equiv,
}

/// The propositional connectives of the theory, found by name and arity (`true`, `false`, `not`,
/// `and`, `or`, `imp`, `equiv`), for the builtins that look at the formula structure
/// (`count_max_d_path`, `is_atom`, ...).
#[derive(Clone, Debug, Default)]
pub(crate) struct Logic {
    /// By operator declaration.
    conns: Vec<Option<Conn>>,
}

impl Logic {
    pub(crate) fn new(
        sig: &dale_logic::Signature,
        name: impl Fn(dale_util::symbol::Symbol) -> String,
    ) -> Self {
        let mut conns = Vec::new();
        for (id, d) in sig.op_decls() {
            let c = match (name(d.name).as_str(), d.args.len()) {
                ("true", 0) => Conn::True,
                ("false", 0) => Conn::False,
                ("not", 1) => Conn::Not,
                ("and", 2) => Conn::And,
                ("or", 2) => Conn::Or,
                ("imp", 2) => Conn::Imp,
                ("equiv", 2) => Conn::Equiv,
                _ => continue,
            };
            if conns.len() <= id.index() {
                conns.resize(id.index() + 1, None);
            }
            conns[id.index()] = Some(c);
        }
        Logic { conns }
    }

    fn conn(&self, pool: &TermPool, t: TermIdx) -> Option<Conn> {
        let d = pool[pool.op_of(t)].decl().index();
        self.conns.get(d).copied().flatten()
    }

    /// A formula that is not built by a connective or a quantifier (a binder of formula sort).
    fn is_atom(&self, pool: &TermPool, t: TermIdx) -> bool {
        if !pool.is_formula(t) || self.conn(pool, t).is_some() {
            return false;
        }
        pool[pool.op_of(t)].bind().is_none()
    }

    /// An atom or the negation of one.
    fn is_literal(&self, pool: &TermPool, t: TermIdx) -> bool {
        self.is_atom(pool, t)
            || (self.conn(pool, t) == Some(Conn::Not) && self.is_atom(pool, pool.subs_of(t)[0]))
    }

    /// KeY's `maxDPath`: the greatest number of formulas on one branch when `t` is decomposed by
    /// the propositional rules, as `(in the succedent, in the antecedent)`. Every formula that is
    /// not a connective counts 1. Both polarities in one pass keep it linear (KeY caches the
    /// values per term instead).
    fn max_d_path(&self, pool: &TermPool, t: TermIdx) -> (i64, i64) {
        let s = pool.subs_of(t);
        let f = |t| self.max_d_path(pool, t);
        match self.conn(pool, t) {
            Some(Conn::And) => {
                let ((ap, an), (bp, bn)) = (f(s[0]), f(s[1]));
                (ap + bp, an.max(bn))
            }
            Some(Conn::Or) => {
                let ((ap, an), (bp, bn)) = (f(s[0]), f(s[1]));
                (ap.max(bp), an + bn)
            }
            Some(Conn::Not) => {
                let (p, n) = f(s[0]);
                (n, p)
            }
            Some(Conn::Imp) => {
                let ((ap, an), (bp, bn)) = (f(s[0]), f(s[1]));
                (an.max(bp), ap + bn)
            }
            Some(Conn::Equiv) => {
                let ((ap, an), (bp, bn)) = (f(s[0]), f(s[1]));
                ((ap + bp).max(an + bn), (an + bp).max(ap + bn))
            }
            _ => (1, 1),
        }
    }
}

// ---------------------------------------------------------------------------------------------
// Evaluation
// ---------------------------------------------------------------------------------------------

/// Where the find of a candidate is.
#[derive(Clone, Copy)]
enum At<'a> {
    /// A term find: the side, index of the formula and position in it.
    Term(Side, usize, &'a PosInTerm),
    /// A sequent find: the (first) found formula.
    Formula(Side, usize),
    None,
}

/// The find term and its parent with the argument index the find is at.
type Walk = (Option<TermIdx>, Option<(TermIdx, u16)>);

/// Evaluates compiled expressions on one candidate.
pub(crate) struct Ev<'a, 'c> {
    cx: &'a CostCtx<'c>,
    logic: &'a Logic,
    at: At<'a>,
    /// The number of `\find` formulas at the start of `bindings.matched()`.
    nfind: usize,
    locals: SmallVec<[Val; 8]>,
    /// The find term and its parent (with the argument index), once walked to.
    walked: Option<Walk>,
}

impl<'a, 'c> Ev<'a, 'c> {
    pub(crate) fn new(cx: &'a CostCtx<'c>, logic: &'a Logic, slots: u32) -> Self {
        let (at, nfind) = match cx.rule.find() {
            Find::Term(_) => (
                cx.find
                    .map_or(At::None, |p| At::Term(p.side, p.index, &p.term_pos)),
                0,
            ),
            Find::Sequent { ante, succ } => {
                let n = ante.is_some() as usize + succ.is_some() as usize;
                let at = cx
                    .bindings
                    .matched()
                    .first()
                    .map_or(At::None, |&(s, i)| At::Formula(s, i as usize));
                (at, n)
            }
            Find::None => (At::None, 0),
        };
        Ev {
            cx,
            logic,
            at,
            nfind,
            locals: SmallVec::from_elem(Val::Err, slots as usize),
            walked: None,
        }
    }

    fn pool(&self) -> &'c TermPool {
        self.cx.pool
    }

    fn formula(&self) -> Option<TermIdx> {
        match self.at {
            At::Term(s, i, _) | At::Formula(s, i) => self.cx.seq.get(s, i),
            At::None => None,
        }
    }

    fn path(&self) -> &[u16] {
        match self.at {
            At::Term(_, _, p) => p.as_slice(),
            _ => &[],
        }
    }

    fn side(&self) -> Option<Side> {
        match self.at {
            At::Term(s, _, _) | At::Formula(s, _) => Some(s),
            At::None => None,
        }
    }

    /// The find term and its parent with the argument index, walked to once per candidate.
    fn walk(&mut self) -> Walk {
        if let Some(w) = self.walked {
            return w;
        }
        let w = match self.formula() {
            None => (None, None),
            Some(mut t) => {
                let mut parent = None;
                for &i in self.path() {
                    parent = Some((t, i));
                    match self.pool().subs_of(t).get(i as usize) {
                        Some(&s) => t = s,
                        None => return (None, None),
                    }
                }
                (Some(t), parent)
            }
        };
        self.walked = Some(w);
        w
    }

    fn find_term(&mut self) -> Option<TermIdx> {
        self.walk().0
    }

    /// The formulas the `\find` matched, as (side, index).
    fn find_places(&self) -> SmallVec<[(Side, u32); 2]> {
        match self.at {
            At::Term(s, i, _) => smallvec::smallvec![(s, i as u32)],
            At::Formula(..) => self.cx.bindings.matched()[..self.nfind].into(),
            At::None => SmallVec::new(),
        }
    }

    /// The terms on the way from the formula down to (excluding) the find term, each with the
    /// index of the argument the way continues in.
    fn ancestors(&self) -> SmallVec<[(TermIdx, u16); 8]> {
        let mut out = SmallVec::new();
        let Some(mut t) = self.formula() else {
            return out;
        };
        for &i in self.path() {
            out.push((t, i));
            t = self.pool().subs_of(t)[i as usize];
        }
        out
    }

    pub(crate) fn eval(&mut self, e: &CExpr) -> Val {
        match e {
            CExpr::Lit(v) => *v,
            CExpr::Local(s) => self.locals[*s as usize],
            CExpr::Sv(sv) => self.cx.bindings.get(*sv).map_or(Val::Err, Val::Term),
            CExpr::Unsupported(_) => Val::Err,
            CExpr::Neg(x) => {
                let v = self.eval(x);
                neg(v)
            }
            CExpr::Not(x) => {
                let v = self.eval(x);
                unary_not(v)
            }
            CExpr::Bin(op @ (BinOp::And | BinOp::Or), a, b) => {
                let short = *op == BinOp::Or;
                match self.eval(a) {
                    Val::Bool(x) if x == short => Val::Bool(x),
                    Val::Bool(_) => match self.eval(b) {
                        Val::Bool(y) => Val::Bool(y),
                        _ => Val::Err,
                    },
                    _ => Val::Err,
                }
            }
            CExpr::Bin(op, a, b) => {
                let x = self.eval(a);
                if x == Val::Err {
                    return Val::Err;
                }
                let y = self.eval(b);
                binary(*op, x, y)
            }
            CExpr::If(c, a, b) => match self.eval(c) {
                Val::Bool(true) => self.eval(a),
                Val::Bool(false) => self.eval(b),
                _ => Val::Err,
            },
            CExpr::Let(s, v, body) => {
                let v = self.eval(v);
                self.locals[*s as usize] = v;
                self.eval(body)
            }
            CExpr::Fold {
                kind,
                slot,
                generator,
                arg,
                body,
            } => self.fold(*kind, *slot, *generator, arg, body),
            CExpr::Call(b, args) => self.call(*b, args),
        }
    }

    fn fold(&mut self, kind: Fold, slot: u32, generator: Gen, arg: &CExpr, body: &CExpr) -> Val {
        let items: SmallVec<[TermIdx; 8]> = match generator {
            Gen::SubTerms => match self.eval(arg) {
                Val::Term(t) => self.pool().subs_of(t).into(),
                _ => return Val::Err,
            },
            Gen::SuperTerms => {
                if matches!(self.at, At::None) {
                    return Val::Err;
                }
                self.ancestors().iter().rev().map(|&(t, _)| t).collect()
            }
        };
        let mut sum = Cost::ZERO;
        for t in items {
            self.locals[slot as usize] = Val::Term(t);
            let v = self.eval(body);
            match (kind, v) {
                (Fold::Sum, v) => match to_cost(v) {
                    Some(c) => sum = sum + c,
                    None => return Val::Err,
                },
                (Fold::Any, Val::Bool(true)) => return Val::Bool(true),
                (Fold::All, Val::Bool(false)) => return Val::Bool(false),
                (_, Val::Bool(_)) => {}
                _ => return Val::Err,
            }
        }
        match kind {
            Fold::Sum => Val::Cost(sum),
            Fold::Any => Val::Bool(false),
            Fold::All => Val::Bool(true),
        }
    }

    fn call(&mut self, b: B, args: &[CExpr]) -> Val {
        if b == B::IsInstantiated {
            return match &args[0] {
                CExpr::Sv(sv) => Val::Bool(self.cx.bindings.get(*sv).is_some()),
                e => match self.eval(e) {
                    Val::Term(_) => Val::Bool(true),
                    _ => Val::Err,
                },
            };
        }
        let mut vs: SmallVec<[Val; 2]> = SmallVec::new();
        for a in args {
            let v = self.eval(a);
            if v == Val::Err {
                return Val::Err;
            }
            vs.push(v);
        }
        let opt = |o: Option<Val>| o.unwrap_or(Val::Err);
        let pool = self.pool();
        let term = |i: usize| match vs.get(i) {
            Some(Val::Term(t)) => Some(*t),
            _ => None,
        };
        let int = |i: usize| match vs.get(i) {
            Some(Val::Int(k)) => Some(*k),
            _ => None,
        };
        match b {
            B::Scale | B::Min | B::Max | B::Abs => cost_fn(b, &vs),
            B::Find => opt(self.find_term().map(Val::Term)),
            B::FindFormula => opt(self.formula().map(Val::Term)),
            B::Assumes => opt((|| {
                let i = usize::try_from(int(0)?).ok()?;
                let &(s, ix) = self.cx.bindings.matched().get(self.nfind + i)?;
                Some(Val::Term(self.cx.seq.get(s, ix as usize)?))
            })()),
            B::Sub => opt((|| {
                let t = term(0)?;
                let i = usize::try_from(int(1)?).ok()?;
                Some(Val::Term(*pool.subs_of(t).get(i)?))
            })()),
            B::Inst => opt(term(0).map(Val::Term)),
            B::IsInstantiated => unreachable!(),
            B::DiffReplacewith => opt(self.diff_replacewith().map(Val::Bool)),
            B::DiffAssumes => {
                let finds = self.find_places();
                let assumes = &self.cx.bindings.matched()[self.nfind..];
                Val::Bool(assumes.iter().all(|a| !finds.contains(a)))
            }
            B::FindDepth => match self.at {
                At::None => Val::Err,
                _ => Val::Int(self.path().len() as i64),
            },
            B::FindAtTop => match self.at {
                At::None => Val::Err,
                _ => Val::Bool(self.path().is_empty()),
            },
            B::FindInAntec => opt(self.side().map(|s| Val::Bool(s == Side::Antecedent))),
            B::Contains => opt((|| {
                let (a, b) = (term(0)?, term(1)?);
                Some(Val::Bool(contains(pool, a, b)))
            })()),
            B::Eq => opt((|| Some(Val::Bool(term(0)? == term(1)?)))()),
            B::IsAtom => opt(term(0).map(|t| Val::Bool(self.logic.is_atom(pool, t)))),
            B::IsLiteral => opt(term(0).map(|t| Val::Bool(self.logic.is_literal(pool, t)))),
            B::HasOp => match (term(0), vs.get(1)) {
                (Some(t), Some(Val::Op(op))) => Val::Bool(pool[pool.op_of(t)].decl() == *op),
                _ => Val::Err,
            },
            B::DirectlyBelow => {
                let (Some(Val::Op(op)), Some(idx)) = (vs.first().copied(), int(1)) else {
                    return Val::Err;
                };
                if matches!(self.at, At::None) {
                    return Val::Err;
                }
                Val::Bool(match self.walk().1 {
                    Some((parent, i)) => {
                        pool[pool.op_of(parent)].decl() == op && (idx == -1 || idx == i as i64)
                    }
                    None => false,
                })
            }
            B::BelowBinder | B::NotBelowQuantifier => {
                if matches!(self.at, At::None) {
                    return Val::Err;
                }
                let formula = pool.formula();
                let below = self.ancestors().iter().any(|&(t, i)| {
                    let op = &pool[pool.op_of(t)];
                    op.binds(i as usize) && (b == B::BelowBinder || op.result() == formula)
                });
                Val::Bool(if b == B::BelowBinder { below } else { !below })
            }
            B::CountMaxDPath => match (self.formula(), self.side()) {
                (Some(f), Some(s)) => {
                    let (pos, neg) = self.logic.max_d_path(pool, f);
                    Val::Int(if s == Side::Succedent { pos } else { neg })
                }
                _ => Val::Err,
            },
        }
    }

    /// No `\replacewith` of a term find rewrites the find term to itself.
    fn diff_replacewith(&mut self) -> Option<bool> {
        let rule: &Rule = self.cx.rule;
        let bindings: &Bindings = self.cx.bindings;
        let find = match self.at {
            At::Term(..) => self.find_term()?,
            _ => return Some(true),
        };
        Some(rule.goals().iter().all(|g| match g.replace {
            Replace::Term(t) => !instance_is(self.pool(), rule, bindings, t, find),
            _ => true,
        }))
    }
}

/// `b` occurs in `a`.
fn contains(pool: &TermPool, a: TermIdx, b: TermIdx) -> bool {
    let mut stack: SmallVec<[TermIdx; 16]> = smallvec::smallvec![a];
    while let Some(t) = stack.pop() {
        if t == b {
            return true;
        }
        stack.extend(pool.subs_of(t).iter().copied());
    }
    false
}
