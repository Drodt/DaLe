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
    BigInt, Bindings, Find, OpDeclId, PosInTerm, Replace, Rule, Side, SvId, TermIdx, TermOrder,
    TermPool,
    arith_shape::{PolyCmp, Roots},
    instance_is,
};
use dale_syn::ir::{BinOp, DefId};
use smallvec::SmallVec;

use crate::cost::{Cost, CostCtx};
use crate::hash::{FxMap, FxSet};
use crate::history::FindAt;
use crate::predict;
use crate::quant::{self, Focus, QuantOps};
use crate::triggers::TriggerOps;

/// A value of the cost language.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum Val {
    Cost(Cost),
    Int(i64),
    Float(f64),
    Bool(bool),
    Term(TermIdx),
    Op(OpDeclId),
    /// The value of an option (`\options`), constant for a proof.
    Opt(DefId),
    Err,
}

/// The shape tests of integer terms (KeY's `ArithTermFeatures`; see
/// [`dale_logic::arith_shape`]).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum IntShape {
    /// Of the sort of the number literals.
    Int,
    Polynomial,
    Monomial,
    Atom,
    /// Not a shape of the term alone: it has a product of two terms that are no literals.
    ContainsProduct,
    Literal,
    NegLiteral,
    Zero,
    One,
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
    /// `is_atom(t, ops...)`: `t` is a formula built by none of the connectives `ops` and not by
    /// a quantifier.
    IsAtom,
    /// `is_literal(t, not, ops...)`: an atom or its negation.
    IsLiteral,
    /// `has_op(t, op)`: the top operator of `t` is (an instance of) `op`.
    HasOp,
    /// `contains_op(t, op)`: `op` occurs in `t`.
    ContainsOp,
    /// `term_smaller_than(a, b)`: `a` is smaller than `b` in the theory's term order.
    TermSmaller,
    /// `literals_smaller_than(a, b, all, exists, eq, not, and, or)` (see [`crate::quant`]).
    LiteralsSmaller,
    /// `clauses_smaller_than(a, b, all, exists, eq, not, and, or)`.
    ClausesSmaller,
    /// `matrix(t)`: `t` without its leading unary binders.
    Matrix,
    /// `binder_prefix(t)`: the number of those binders.
    BinderPrefix,
    /// `is_polynomial(t)`, `is_monomial(t)`, ...
    IntShape(IntShape),
    /// `monomials_smaller_than(a, b)` (KeY's `MonomialsSmallerThanFeature`).
    MonomialsSmaller,
    /// `atoms_smaller_than(a, b)` (KeY's `AtomsSmallerThanFeature`).
    AtomsSmaller,
    /// `monomial_reducible(a, b)`: the monomial `a` can be reduced by `b` (KeY's
    /// `ReducibleMonomialsFeature.createReducible`).
    MonomialReducible,
    /// `monomials_coprime(a, b)`: the monomials have no factor in common (KeY's
    /// `TrivialMonomialLCRFeature`).
    MonomialsCoprime,
    /// `product_within(a, b, t)`: the factors of the product of the monomials `a` and `b` are among
    /// those of the monomial `t`, literals aside (KeY's `InEquationMultFeature.totallyBounded`);
    /// `product_is(a, b, t)`: they are the same (`exactlyBounded`).
    ProductWithin {
        exactly: bool,
    },
    /// `is_root(x, r, f, eq, leq)`: `x = r` is the only solution of the formula `f` on a power of
    /// `x` ([`TermPool::root_solutions`]).
    IsRoot,
    /// `ruleset_applications`: how many steps of the branch applied one of the rules given as
    /// arguments (KeY's `BranchMultiplicationCountFeature`).
    Applications,
    /// `poly_lt(a, b[, ka, kb[, off]])`, ...: `ka * a` compares to `kb * b + off` (KeY's
    /// `PolynomialValuesCmpFeature`); the coefficients are literals or integers.
    Poly(PolyCmp),
    /// `eliminable_quantifier(t, all, exists, eq, not, and, or)`.
    EliminableQuantifier,
    /// `splittable_quantified(f, all, exists, and, or)`.
    SplittableQuantified,
    Scale,
    Min,
    Max,
    Abs,
    /// `directly_below_op_at_idx(op, i)`: the find term is argument `i` of an `op` term (any
    /// argument for `i = -1`).
    DirectlyBelow,
    /// `find_rightish(add, eq)`: how often the path to the find goes to the left of an `add` or the
    /// right of an `eq` (KeY's `FindRightishFeature`): 0 for the biggest summand of a left side.
    FindRightish,
    /// `subsumed_modulus(d, mod)`: the find is, below sums and products only, in the numerator of
    /// a `mod` by a literal that divides the literal `d` (KeY's `exSubsumedModulus`).
    SubsumedModulus,
    NotBelowQuantifier,
    BelowBinder,
    /// `count_max_d_path(not, and, or, imp, equiv)`.
    CountMaxDPath,
    /// `count_pos_d_path(not, and, or, imp, equiv)`.
    CountPosDPath,
    /// `pure_pos_d_path(not, and, or, imp, equiv)`.
    PurePosDPath,
    /// `allowed_cut_position(not, and, or, imp)`.
    AllowedCutPosition,
    /// `count_occurrences(t)`: how often `t` occurs as a subterm in the formulas of the sequent
    /// (`sequent` stage).
    CountOccurrences,
    /// `predict_instance(f, t)`: the predicted cost of instantiating the universal formula `f`
    /// with `t` (see the `predict` module; `sequent` stage).
    PredictInstance,
    /// `polarity_occurrences(t, not, and, or, imp, equiv)`: how strongly `t` is connected to the
    /// sequent (KeY's `PolarityOccurrenceTieBreak`; `sequent` stage).
    PolarityOccurrences,
    /// The guard `no_duplicate_app` (or `eq_no_duplicate_app`) passes: the rule was not applied
    /// on the branch with the same instantiation at the same find (`history` stage).
    NotApplied,
    /// The guard `no_duplicate_app_mod_pos` passes: the same, at any find.
    NotAppliedModPos,
}

/// The generators of `sum`, `any` and `all`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Gen {
    /// `sub_terms(t)`: the arguments of `t`, from the first.
    SubTerms,
    /// `left_spine(t, op)`: the operands of the left-nested `op` chain `t`, from the left.
    LeftSpine(OpDeclId),
    /// `operands(t, op)`: the operands of the `op` tree `t` in any nesting, from the left.
    Operands(OpDeclId),
    /// `super_terms(find)`: the terms above the find term, from its parent up to the formula.
    SuperTerms,
    /// `cut_positions(not, and, or, imp)`: the subformulas of the find formula reachable through
    /// the branching connectives only (see [`cut_positions`]), the formula itself first.
    CutPositions(CutConns),
    /// `sequent_formulas()`: the formulas of the sequent, antecedent first (`sequent` stage).
    SequentFormulas,
    /// `antec_formulas()`, `succ_formulas()`: those of one side.
    AntecFormulas,
    SuccFormulas,
}

/// A compiled `x in generator` of an `instantiate`.
#[derive(Clone, Debug)]
pub(crate) struct Loop {
    /// The local of `x`.
    pub slot: u32,
    pub generator: Gen,
    /// The argument of the generator, as in [`CExpr::Fold`].
    pub arg: CExpr,
}

/// What an expression reads beyond the candidate.
#[derive(Clone, Copy, Debug, Default)]
pub(crate) struct Reads {
    pub sequent: bool,
    pub history: bool,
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

    /// Whether `self` reads the rest of the sequent or the history.
    pub(crate) fn reads(&self) -> Reads {
        let mut r = Reads::default();
        self.walk(&mut |e| match e {
            CExpr::Call(B::CountOccurrences | B::PredictInstance | B::PolarityOccurrences, _) => {
                r.sequent = true
            }
            CExpr::Call(B::NotApplied | B::NotAppliedModPos, _) => r.history = true,
            // `sequent`, as it reads the steps of other rules too: computed on every goal (see
            // `CostModel::reads_sequent`)
            CExpr::Call(B::Applications, _) => {
                r.history = true;
                r.sequent = true;
            }
            CExpr::Fold {
                generator: Gen::SequentFormulas | Gen::AntecFormulas | Gen::SuccFormulas,
                ..
            } => r.sequent = true,
            _ => {}
        });
        r
    }

    /// `self` with every guard passing: `no_duplicate_app` and its kin are `true`.
    pub(crate) fn without_guards(&self) -> CExpr {
        let rec = |x: &CExpr| Box::new(x.without_guards());
        match self {
            CExpr::Call(B::NotApplied | B::NotAppliedModPos, _) => CExpr::Lit(Val::Bool(true)),
            CExpr::Lit(_) | CExpr::Local(_) | CExpr::Sv(_) | CExpr::Unsupported(_) => self.clone(),
            CExpr::Call(b, args) => {
                CExpr::Call(*b, args.iter().map(|a| a.without_guards()).collect())
            }
            CExpr::Neg(x) => CExpr::Neg(rec(x)),
            CExpr::Not(x) => CExpr::Not(rec(x)),
            CExpr::Bin(op, a, b) => CExpr::Bin(*op, rec(a), rec(b)),
            CExpr::If(c, a, b) => CExpr::If(rec(c), rec(a), rec(b)),
            CExpr::Let(s, a, b) => CExpr::Let(*s, rec(a), rec(b)),
            CExpr::Fold {
                kind,
                slot,
                generator,
                arg,
                body,
            } => CExpr::Fold {
                kind: *kind,
                slot: *slot,
                generator: *generator,
                arg: rec(arg),
                body: rec(body),
            },
        }
    }

    /// Calls `f` on `self` and every subexpression.
    pub(crate) fn walk(&self, f: &mut impl FnMut(&CExpr)) {
        f(self);
        match self {
            CExpr::Lit(_) | CExpr::Local(_) | CExpr::Sv(_) | CExpr::Unsupported(_) => {}
            CExpr::Call(_, args) => args.iter().for_each(|a| a.walk(f)),
            CExpr::Neg(x) | CExpr::Not(x) => x.walk(f),
            CExpr::Bin(_, a, b) | CExpr::Let(_, a, b) => {
                a.walk(f);
                b.walk(f);
            }
            CExpr::If(c, a, b) => {
                c.walk(f);
                a.walk(f);
                b.walk(f);
            }
            CExpr::Fold { arg, body, .. } => {
                arg.walk(f);
                body.walk(f);
            }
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
        (Val::Op(_), Val::Op(_)) | (Val::Term(_), Val::Term(_)) | (Val::Opt(_), Val::Opt(_)) => {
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
// The connectives: given to the builtins that look at the formula structure
// ---------------------------------------------------------------------------------------------

/// The top operator of `t` is (an instance of) one of `ops`.
fn op_in(pool: &TermPool, t: TermIdx, ops: &[OpDeclId]) -> bool {
    ops.contains(&pool[pool.op_of(t)].decl())
}

/// `is_atom(t, ops...)`: a formula whose top operator is none of the connectives `ops` and not a
/// quantifier (a binder).
fn is_atom(pool: &TermPool, t: TermIdx, ops: &[OpDeclId]) -> bool {
    pool.is_formula(t) && !op_in(pool, t, ops) && pool[pool.op_of(t)].bind().is_none()
}

/// `is_literal(t, not, ops...)`: an atom or the negation `not` of one. `not` counts as a
/// connective too.
fn is_literal(pool: &TermPool, t: TermIdx, not: OpDeclId, ops: &[OpDeclId]) -> bool {
    let atom = |t| !op_in(pool, t, &[not]) && is_atom(pool, t, ops);
    atom(t) || (pool[pool.op_of(t)].decl() == not && matches!(pool.subs_of(t), [a] if atom(*a)))
}

/// The propositional connectives of `count_max_d_path(not, and, or, imp, equiv)`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
struct Conns {
    not: OpDeclId,
    and: OpDeclId,
    or: OpDeclId,
    imp: OpDeclId,
    equiv: OpDeclId,
}

/// KeY's `maxDPath`: the greatest number of formulas on one branch when `t` is decomposed by
/// the propositional rules, as `(in the succedent, in the antecedent)`. Every formula that is not
/// built by one of the connectives counts 1 (a connective applied to an unexpected number of
/// arguments too). Both polarities in one pass keep it linear (KeY caches the values per term
/// instead).
fn max_d_path(pool: &TermPool, c: &Conns, t: TermIdx) -> (i64, i64) {
    let f = |t| max_d_path(pool, c, t);
    let op = pool[pool.op_of(t)].decl();
    match *pool.subs_of(t) {
        [a] if op == c.not => {
            let (p, n) = f(a);
            (n, p)
        }
        [a, b] if op == c.and => {
            let ((ap, an), (bp, bn)) = (f(a), f(b));
            (ap + bp, an.max(bn))
        }
        [a, b] if op == c.or => {
            let ((ap, an), (bp, bn)) = (f(a), f(b));
            (ap.max(bp), an + bn)
        }
        [a, b] if op == c.imp => {
            let ((ap, an), (bp, bn)) = (f(a), f(b));
            (an.max(bp), ap + bn)
        }
        [a, b] if op == c.equiv => {
            let ((ap, an), (bp, bn)) = (f(a), f(b));
            ((ap + bp).max(an + bn), (an + bp).max(ap + bn))
        }
        _ => (1, 1),
    }
}

/// A formula whose polarity does not matter for the d-path builtins (KeY's `alwaysReplace`):
/// one built by a binder (quantifier, modality).
fn is_binder(pool: &TermPool, t: TermIdx) -> bool {
    pool[pool.op_of(t)].bind().is_some()
}

/// KeY's `maxPosPath`: the greatest number of positive literals (as a formula of the antecedent)
/// on one branch, as `(in the succedent, in the antecedent)` like [`max_d_path`]. A formula built
/// by a binder counts 1 in both polarities.
fn pos_d_path(pool: &TermPool, c: &Conns, t: TermIdx) -> (i64, i64) {
    let f = |t| pos_d_path(pool, c, t);
    let op = pool[pool.op_of(t)].decl();
    match *pool.subs_of(t) {
        [a] if op == c.not => {
            let (p, n) = f(a);
            (n, p)
        }
        [a, b] if op == c.and => {
            let ((ap, an), (bp, bn)) = (f(a), f(b));
            (ap + bp, an.max(bn))
        }
        [a, b] if op == c.or => {
            let ((ap, an), (bp, bn)) = (f(a), f(b));
            (ap.max(bp), an + bn)
        }
        [a, b] if op == c.imp => {
            let ((ap, an), (bp, bn)) = (f(a), f(b));
            (an.max(bp), ap + bn)
        }
        [a, b] if op == c.equiv => {
            let ((ap, an), (bp, bn)) = (f(a), f(b));
            ((ap + bp).max(an + bn), (an + bp).max(ap + bn))
        }
        _ if is_binder(pool, t) => (1, 1),
        _ => (0, 1),
    }
}

/// KeY's `purePosPath`: `t` has a d-path of positive literals only (as a formula of the
/// antecedent), as `(in the succedent, in the antecedent)` like [`max_d_path`]. A formula built
/// by a binder counts as such a path in both polarities.
fn pure_pos_d_path(pool: &TermPool, c: &Conns, t: TermIdx) -> (bool, bool) {
    let f = |t| pure_pos_d_path(pool, c, t);
    let op = pool[pool.op_of(t)].decl();
    match *pool.subs_of(t) {
        [a] if op == c.not => {
            let (p, n) = f(a);
            (n, p)
        }
        [a, b] if op == c.and => {
            let ((ap, an), (bp, bn)) = (f(a), f(b));
            (ap && bp, an || bn)
        }
        [a, b] if op == c.or => {
            let ((ap, an), (bp, bn)) = (f(a), f(b));
            (ap || bp, an && bn)
        }
        [a, b] if op == c.imp => {
            let ((ap, an), (bp, bn)) = (f(a), f(b));
            (an || bp, ap && bn)
        }
        [a, b] if op == c.equiv => {
            let ((ap, an), (bp, bn)) = (f(a), f(b));
            ((ap && bp) || (an && bn), (an && bp) || (ap && bn))
        }
        _ if is_binder(pool, t) => (true, true),
        _ => (false, true),
    }
}

/// The connectives of `allowed_cut_position(not, and, or, imp)` and `cut_positions(..)`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct CutConns {
    pub(crate) not: OpDeclId,
    pub(crate) and: OpDeclId,
    pub(crate) or: OpDeclId,
    pub(crate) imp: OpDeclId,
}

impl CutConns {
    pub(crate) fn from_ops(ops: &[OpDeclId]) -> Option<Self> {
        match *ops {
            [not, and, or, imp] => Some(CutConns { not, and, or, imp }),
            _ => None,
        }
    }

    /// How the cut positions continue below `t` (a formula of the antecedent iff `negated`): the
    /// arguments to descend into, each with its polarity. Only the branching connectives (`and`
    /// in the succedent, `or` and `imp` in the antecedent) and `not` are descended through.
    fn below(&self, pool: &TermPool, t: TermIdx, negated: bool) -> SmallVec<[(TermIdx, bool); 2]> {
        let op = pool[pool.op_of(t)].decl();
        match *pool.subs_of(t) {
            [a] if op == self.not => smallvec::smallvec![(a, !negated)],
            [a, b] if op == (if negated { self.or } else { self.and }) => {
                smallvec::smallvec![(a, negated), (b, negated)]
            }
            [a, b] if negated && op == self.imp => smallvec::smallvec![(a, !negated), (b, negated)],
            _ => SmallVec::new(),
        }
    }
}

/// KeY's `AllowedCutPositionsGenerator`: the subformulas of `formula` (a formula of the
/// antecedent iff `antec`) reachable through the branching connectives only, `formula` first.
/// Cutting on one of them splits the goal like the `beta` rules would.
fn cut_positions(
    pool: &TermPool,
    c: &CutConns,
    formula: TermIdx,
    antec: bool,
) -> SmallVec<[TermIdx; 8]> {
    let mut out = SmallVec::new();
    let mut stack: SmallVec<[(TermIdx, bool); 8]> = smallvec::smallvec![(formula, antec)];
    while let Some((t, negated)) = stack.pop() {
        out.push(t);
        // Reversed, so the first argument is visited first.
        stack.extend(c.below(pool, t, negated).into_iter().rev());
    }
    out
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
    order: &'a TermOrder,
    /// The roles of operators in quantifier instantiation (for `predict_instance`).
    roles: &'a TriggerOps,
    at: At<'a>,
    /// The number of `\find` formulas at the start of `bindings.matched()`.
    nfind: usize,
    locals: SmallVec<[Val; 8]>,
    /// The find term and its parent (with the argument index), once walked to.
    walked: Option<Walk>,
    /// The worker's polarities of formulas, if the caller has them (instantiation).
    polarities: Option<&'a std::cell::RefCell<Polarities>>,
    /// The worker's assumed literals of the goal, if the caller has them (instantiation).
    assumed: Option<&'a std::cell::RefCell<predict::Assumed>>,
    /// The quantified formula being instantiated and the trigger match the instance came from,
    /// for `predict_instance` of that formula (instantiation).
    trigger_match: Option<(TermIdx, &'a [(u32, TermIdx)])>,
}

impl<'a, 'c> Ev<'a, 'c> {
    pub(crate) fn new(
        cx: &'a CostCtx<'c>,
        order: &'a TermOrder,
        roles: &'a TriggerOps,
        slots: u32,
    ) -> Self {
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
            order,
            roles,
            at,
            nfind,
            locals: SmallVec::from_elem(Val::Err, slots as usize),
            walked: None,
            polarities: None,
            assumed: None,
            trigger_match: None,
        }
    }

    /// Evaluates `polarity_occurrences` with the worker's cache of formula polarities.
    pub(crate) fn with_polarities(mut self, p: &'a std::cell::RefCell<Polarities>) -> Self {
        self.polarities = Some(p);
        self
    }

    /// Evaluates `predict_instance` of `formula` with the other variables `binding` binds (see the
    /// `predict` module).
    pub(crate) fn with_trigger_match(
        mut self,
        formula: TermIdx,
        binding: &'a [(u32, TermIdx)],
    ) -> Self {
        self.trigger_match = Some((formula, binding));
        self
    }

    /// Evaluates `predict_instance` with the worker's assumed literals.
    pub(crate) fn with_assumed(mut self, a: &'a std::cell::RefCell<predict::Assumed>) -> Self {
        self.assumed = Some(a);
        self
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

    /// What `generator` yields, with the argument `arg`; `None` if it is not defined.
    fn items(&mut self, generator: Gen, arg: &CExpr) -> Option<SmallVec<[TermIdx; 8]>> {
        Some(match generator {
            Gen::SubTerms => match self.eval(arg) {
                Val::Term(t) => self.pool().subs_of(t).into(),
                _ => return None,
            },
            Gen::LeftSpine(op) => match self.eval(arg) {
                Val::Term(t) => quant::left_spine(self.pool(), t, op),
                _ => return None,
            },
            Gen::Operands(op) => match self.eval(arg) {
                Val::Term(t) => quant::operands(self.pool(), t, op),
                _ => return None,
            },
            Gen::SuperTerms => {
                if matches!(self.at, At::None) {
                    return None;
                }
                self.ancestors().iter().rev().map(|&(t, _)| t).collect()
            }
            Gen::CutPositions(c) => match (self.formula(), self.side()) {
                (Some(f), Some(s)) => cut_positions(self.pool(), &c, f, s == Side::Antecedent),
                _ => return None,
            },
            Gen::SequentFormulas => self.cx.seq.iter().map(|(_, f)| f).collect(),
            Gen::AntecFormulas => self.cx.seq.antecedent().iter().copied().collect(),
            Gen::SuccFormulas => self.cx.seq.succedent().iter().copied().collect(),
        })
    }

    /// Calls `f` for every choice of the variables of `loops`, the first loop outermost. A
    /// generator that is not defined yields nothing.
    pub(crate) fn for_each(&mut self, loops: &[Loop], f: &mut dyn FnMut(&mut Self)) {
        let [l, rest @ ..] = loops else {
            return f(self);
        };
        for t in self.items(l.generator, &l.arg).unwrap_or_default() {
            self.locals[l.slot as usize] = Val::Term(t);
            self.for_each(rest, f);
        }
    }

    fn fold(&mut self, kind: Fold, slot: u32, generator: Gen, arg: &CExpr, body: &CExpr) -> Val {
        let Some(items) = self.items(generator, arg) else {
            return Val::Err;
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
            B::IsAtom => opt((|| {
                Some(Val::Bool(is_atom(pool, term(0)?, &ops(&vs[1..])?)))
            })()),
            B::IsLiteral => opt((|| {
                let Val::Op(not) = *vs.get(1)? else {
                    return None;
                };
                Some(Val::Bool(is_literal(pool, term(0)?, not, &ops(&vs[2..])?)))
            })()),
            B::TermSmaller => match (term(0), term(1)) {
                (Some(a), Some(b)) => Val::Bool(self.order.less(pool, a, b)),
                _ => Val::Err,
            },
            B::Matrix => opt(term(0).map(|t| Val::Term(quant::matrix(pool, t)))),
            B::BinderPrefix => opt(term(0).map(|t| Val::Int(quant::binder_prefix(pool, t)))),
            B::IntShape(shape) => opt(term(0).map(|t| {
                Val::Bool(match shape {
                    IntShape::Int => pool.is_int(t),
                    IntShape::Polynomial => pool.is_polynomial(t),
                    IntShape::Monomial => pool.is_monomial(t),
                    IntShape::Atom => pool.is_int_atom(t),
                    IntShape::ContainsProduct => pool.contains_product(t),
                    IntShape::Literal => pool.is_int_literal(t),
                    IntShape::NegLiteral => pool.is_neg_literal(t),
                    IntShape::Zero => pool.is_digit_literal(t, 0),
                    IntShape::One => pool.is_digit_literal(t, 1),
                })
            })),
            B::MonomialsSmaller => match (term(0), term(1)) {
                (Some(a), Some(b)) => Val::Bool(self.order.monomials_smaller_than(pool, a, b)),
                _ => Val::Err,
            },
            B::AtomsSmaller => match (term(0), term(1)) {
                (Some(a), Some(b)) => Val::Bool(self.order.atoms_smaller_than(pool, a, b)),
                _ => Val::Err,
            },
            B::MonomialReducible | B::MonomialsCoprime => match (term(0), term(1)) {
                (Some(x), Some(y)) => match (pool.monomial(x), pool.monomial(y)) {
                    (Some(x), Some(y)) if b == B::MonomialReducible => {
                        Val::Bool(x.reducible_by(&y))
                    }
                    (Some(x), Some(y)) => Val::Bool(x.coprime(&y)),
                    _ => Val::Err,
                },
                _ => Val::Err,
            },
            B::IsRoot => match (term(0), term(1), term(2), vs.get(3), vs.get(4)) {
                (Some(x), Some(r), Some(f), Some(&Val::Op(eq)), Some(&Val::Op(leq))) => {
                    Val::Bool(match pool.root_solutions(f, eq, leq, None) {
                        Some((y, Roots::Eq(v))) => x == y && pool.literal_value(r) == Some(v),
                        _ => false,
                    })
                }
                _ => Val::Err,
            },
            B::ProductWithin { exactly } => opt((|| {
                let m = |i| term(i).and_then(|t| pool.monomial(t));
                Some(Val::Bool(m(2)?.subsumes_product(&m(0)?, &m(1)?, exactly)))
            })()),
            B::Poly(cmp) => {
                let int_arg = |i: usize, default: i64| match vs.get(i) {
                    None => Some(BigInt::from(default)),
                    Some(Val::Int(k)) => Some(BigInt::from(*k)),
                    Some(Val::Term(t)) => pool.literal_value(*t),
                    _ => None,
                };
                match (
                    term(0),
                    term(1),
                    int_arg(2, 1),
                    int_arg(3, 1),
                    int_arg(4, 0),
                ) {
                    (Some(a), Some(b), Some(ka), Some(kb), Some(off)) => {
                        opt(pool.poly_cmp(cmp, a, &ka, b, &kb, &off).map(Val::Bool))
                    }
                    _ => Val::Err,
                }
            }
            B::EliminableQuantifier => {
                match (
                    term(0),
                    ops(&vs[1..]).as_deref().and_then(QuantOps::from_ops),
                ) {
                    (Some(t), Some(q)) => Val::Bool(q.eliminable_quantifier(pool, t)),
                    _ => Val::Err,
                }
            }
            B::SplittableQuantified => opt((|| {
                let t = term(0)?;
                let ops = ops(&vs[1..])?;
                QuantOps::splittable_quantified(pool, &ops, t).map(Val::Bool)
            })()),
            B::LiteralsSmaller | B::ClausesSmaller => {
                let (Some(x), Some(y), Some(q)) = (
                    term(0),
                    term(1),
                    ops(&vs[2..]).as_deref().and_then(QuantOps::from_ops),
                ) else {
                    return Val::Err;
                };
                let ancestors = self.ancestors();
                let focus = Focus {
                    ancestors: &ancestors,
                    find: self.find_term(),
                };
                Val::Bool(if b == B::LiteralsSmaller {
                    q.literals_less(pool, self.order, x, y, &focus)
                } else {
                    q.clauses_less(pool, self.order, x, y, &focus)
                })
            }
            B::ContainsOp => match (term(0), vs.get(1)) {
                (Some(t), Some(Val::Op(op))) => {
                    let mut stack: SmallVec<[TermIdx; 16]> = smallvec::smallvec![t];
                    let mut found = false;
                    while let (false, Some(u)) = (found, stack.pop()) {
                        found = pool[pool.op_of(u)].decl() == *op;
                        stack.extend(pool.subs_of(u).iter().copied());
                    }
                    Val::Bool(found)
                }
                _ => Val::Err,
            },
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
            B::FindRightish => {
                let (Some(&Val::Op(add)), Some(&Val::Op(eq))) = (vs.first(), vs.get(1)) else {
                    return Val::Err;
                };
                if matches!(self.at, At::None) {
                    return Val::Err;
                }
                let up = self.ancestors();
                let pool = self.pool();
                let n = up
                    .iter()
                    .filter(|&&(t, i)| {
                        let d = pool[pool.op_of(t)].decl();
                        (d == add && i == 0) || (d == eq && i == 1)
                    })
                    .count();
                Val::Int(n as i64)
            }
            B::SubsumedModulus => {
                let (Some(d), Some(Val::Op(md))) = (term(0), vs.get(1).copied()) else {
                    return Val::Err;
                };
                if matches!(self.at, At::None) {
                    return Val::Err;
                }
                let up = self.ancestors();
                let pool = self.pool();
                let hit = up
                    .iter()
                    .rev()
                    .find(|&&(t, _)| !pool.is_sum_or_product(t))
                    .is_some_and(|&(t, i)| {
                        i == 0
                            && pool[pool.op_of(t)].decl() == md
                            && pool
                                .subs_of(t)
                                .get(1)
                                .is_some_and(|&m| pool.is_literal_multiple(d, m))
                    });
                Val::Bool(hit)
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
            B::CountMaxDPath | B::CountPosDPath | B::PurePosDPath => {
                match (self.formula(), self.side(), ops(&vs).as_deref()) {
                    (Some(f), Some(s), Some(&[not, and, or, imp, equiv])) => {
                        let c = Conns {
                            not,
                            and,
                            or,
                            imp,
                            equiv,
                        };
                        let succ = s == Side::Succedent;
                        let pick = |(pos, neg)| if succ { pos } else { neg };
                        match b {
                            B::CountMaxDPath => Val::Int(pick(max_d_path(pool, &c, f))),
                            B::CountPosDPath => Val::Int(pick(pos_d_path(pool, &c, f))),
                            _ => {
                                let (pos, neg) = pure_pos_d_path(pool, &c, f);
                                Val::Bool(if succ { pos } else { neg })
                            }
                        }
                    }
                    _ => Val::Err,
                }
            }
            B::AllowedCutPosition => {
                let (Some(c), Some(s)) = (
                    ops(&vs).as_deref().and_then(CutConns::from_ops),
                    self.side(),
                ) else {
                    return Val::Err;
                };
                // KeY's `AllowedCutPositionFeature`: the find is reachable through the branching
                // connectives only, or below a binder (where the rule decides).
                let mut negated = s == Side::Antecedent;
                for (t, i) in self.ancestors() {
                    let next = c.below(pool, t, negated);
                    if next.is_empty() {
                        return Val::Bool(is_binder(pool, t));
                    }
                    let Some(&(_, n)) = next.get(i as usize) else {
                        return Val::Err;
                    };
                    negated = n;
                }
                Val::Bool(true)
            }
            B::CountOccurrences => match term(0) {
                Some(t) => Val::Int(
                    self.cx
                        .seq
                        .iter()
                        .map(|(_, f)| occurrences(pool, f, t))
                        .sum::<u64>() as i64,
                ),
                None => Val::Err,
            },
            B::PolarityOccurrences => match (term(0), ops(&vs[1..]).as_deref()) {
                (Some(t), Some(&[not, and, or, imp, equiv])) => {
                    let c = Conns {
                        not,
                        and,
                        or,
                        imp,
                        equiv,
                    };
                    Val::Int(match self.polarities {
                        Some(p) => p.borrow_mut().occurrences(pool, &c, self.cx.seq, t),
                        None => polarity_occurrences(pool, &c, self.cx.seq, t),
                    })
                }
                _ => Val::Err,
            },
            B::PredictInstance => match (term(0), term(1)) {
                (Some(f), Some(t)) => match self.assumed {
                    Some(a) => predict::predict_cached(
                        pool,
                        self.roles,
                        &mut a.borrow_mut(),
                        self.cx.seq,
                        f,
                        t,
                        match self.trigger_match {
                            Some((g, b)) if g == f => b,
                            _ => &[],
                        },
                    ),
                    None => predict::predict(pool, self.roles, self.cx.seq, f, t),
                }
                .map_or(Val::Err, Val::Int),
                _ => Val::Err,
            },
            B::Applications => {
                let Some(hist) = self.cx.hist else {
                    return Val::Err;
                };
                let n = hist
                    .steps()
                    .filter(|s| vs.contains(&Val::Int(s.rule as i64)))
                    .count();
                Val::Int(n as i64)
            }
            B::NotApplied | B::NotAppliedModPos => {
                let cx = self.cx;
                let Some(hist) = cx.hist else {
                    return Val::Err;
                };
                let at =
                    (b == B::NotApplied).then(|| FindAt::of(cx.rule, cx.seq, cx.find, cx.bindings));
                Val::Bool(!hist.applied(cx.rule_id, cx.bindings, at.as_ref()))
            }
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

/// The polarities of formulas, kept by a worker (in its [`InstCache`](crate::InstCache)) for
/// `polarity_occurrences`: a formula's subterms are walked once, when the formula is first
/// asked about, rather than once per instance and goal. Formulas are hash-consed and a child
/// goal keeps most of its parent's, so most goals only walk their new formulas.
#[derive(Default)]
pub(crate) struct Polarities {
    /// Per formula, side and connectives: [`formula_polarities`].
    of: FxMap<(TermIdx, Side, Conns), FxMap<TermIdx, bool>>,
    /// The goal of `results`; holding its sequent keeps the address of its sides unique.
    goal: Option<dale_logic::Sequent>,
    /// The results for the terms asked about in `goal` (several instances share a term).
    results: FxMap<(TermIdx, Conns), i64>,
}

impl Polarities {
    /// Formulas kept before the cache is emptied (a long search sees many formulas once).
    const MAX: usize = 1 << 16;

    /// Forgets everything: the indices may denote other terms in another pool.
    pub(crate) fn clear(&mut self) {
        self.of.clear();
        self.goal = None;
        self.results.clear();
    }

    /// [`polarity_occurrences`], from the cached polarities of the formulas of `seq`.
    fn occurrences(
        &mut self,
        pool: &TermPool,
        c: &Conns,
        seq: &dale_logic::Sequent,
        t: TermIdx,
    ) -> i64 {
        let same_side =
            |a: &[TermIdx], b: &[TermIdx]| a.as_ptr() == b.as_ptr() && a.len() == b.len();
        if !self.goal.as_ref().is_some_and(|g| {
            same_side(g.antecedent(), seq.antecedent()) && same_side(g.succedent(), seq.succedent())
        }) {
            self.goal = Some(seq.clone());
            self.results.clear();
        }
        if let Some(&n) = self.results.get(&(t, *c)) {
            return n;
        }
        if self.of.len() > Self::MAX {
            self.of.clear();
        }
        let constant = pool.subs_of(t).is_empty();
        let mut n = 0;
        for (side, f) in seq.iter() {
            let p = self
                .of
                .entry((f, side, *c))
                .or_insert_with(|| formula_polarities(pool, c, f, side));
            if let Some(&goal) = p.get(&t) {
                n += 1 + i64::from(constant && goal);
            }
        }
        self.results.insert((t, *c), n);
        n
    }
}

/// The subterms of the formula `f` on `side`, each with whether it occurs at proving polarity
/// (see [`polarity_occurrences`]).
fn formula_polarities(pool: &TermPool, c: &Conns, f: TermIdx, side: Side) -> FxMap<TermIdx, bool> {
    let proving: i8 = if side == Side::Succedent { 1 } else { -1 };
    let mut out: FxMap<TermIdx, bool> = FxMap::default();
    let mut seen: FxSet<(TermIdx, i8, bool)> = FxSet::default();
    let mut todo: SmallVec<[(TermIdx, i8, bool); 16]> = SmallVec::from_slice(&[(f, 1, false)]);
    while let Some((u, pol, frozen)) = todo.pop() {
        if !seen.insert((u, pol, frozen)) {
            continue;
        }
        *out.entry(u).or_default() |= pol == proving;
        let op = pool[pool.op_of(u)].decl();
        for (i, &s) in pool.subs_of(u).iter().enumerate() {
            todo.push(if frozen {
                (s, pol, true)
            } else if op == c.not || (op == c.imp && i == 0) {
                (s, -pol, false)
            } else if op == c.and || op == c.or || op == c.imp {
                (s, pol, false)
            } else if op == c.equiv || is_binder(pool, u) {
                (s, 0, false)
            } else {
                (s, pol, true)
            });
        }
    }
    out
}

/// How often `t` occurs in `f` (as `f` itself or below it). Hash-consing makes subterms shared,
/// so a subterm is counted once per occurrence, not once per term.
/// KeY's `PolarityOccurrenceTieBreak.polarityValue` before capping: the number of formulas of
/// `seq` that contain `t`, plus, if `t` is a constant, the number in which it occurs at *proving
/// polarity* (in the succedent positively, in the antecedent negatively). The polarity relative to
/// a formula is flipped by `not` and the left side of `imp`, kept by `and`, `or` and the right side
/// of `imp`, neutral below `equiv` and binders, and frozen inside an atom.
///
/// Unlike KeY, the condition of an if-then-else is not neutral and its branches do not keep the
/// polarity: it is read as an atom (no operator is known as a conditional here).
fn polarity_occurrences(pool: &TermPool, c: &Conns, seq: &dale_logic::Sequent, t: TermIdx) -> i64 {
    let constant = pool.subs_of(t).is_empty();
    let mut n = 0;
    let mut seen: crate::hash::FxSet<(TermIdx, i8, bool)> = Default::default();
    for (side, f) in seq.iter() {
        let proving: i8 = if side == Side::Succedent { 1 } else { -1 };
        let (mut any, mut goal) = (false, false);
        seen.clear();
        let mut todo: SmallVec<[(TermIdx, i8, bool); 16]> = SmallVec::from_slice(&[(f, 1, false)]);
        while let Some((u, pol, frozen)) = todo.pop() {
            if !seen.insert((u, pol, frozen)) {
                continue;
            }
            if u == t {
                any = true;
                goal |= pol == proving;
                if !constant || goal {
                    break;
                }
                continue;
            }
            let op = pool[pool.op_of(u)].decl();
            for (i, &s) in pool.subs_of(u).iter().enumerate() {
                let next = if frozen {
                    (s, pol, true)
                } else if op == c.not || (op == c.imp && i == 0) {
                    (s, -pol, false)
                } else if op == c.and || op == c.or || op == c.imp {
                    (s, pol, false)
                } else if op == c.equiv || is_binder(pool, u) {
                    (s, 0, false)
                } else {
                    (s, pol, true)
                };
                todo.push(next);
            }
        }
        n += i64::from(any) + i64::from(constant && goal);
    }
    n
}

fn occurrences(pool: &TermPool, f: TermIdx, t: TermIdx) -> u64 {
    let mut n = 0;
    let mut todo: SmallVec<[TermIdx; 16]> = SmallVec::from_slice(&[f]);
    while let Some(u) = todo.pop() {
        if u == t {
            n += 1;
            // a term does not contain itself strictly
            continue;
        }
        todo.extend_from_slice(pool.subs_of(u));
    }
    n
}

/// The operators among `vs`, if all of them are operators.
fn ops(vs: &[Val]) -> Option<SmallVec<[OpDeclId; 8]>> {
    vs.iter()
        .map(|v| match v {
            Val::Op(o) => Some(*o),
            _ => None,
        })
        .collect()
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
