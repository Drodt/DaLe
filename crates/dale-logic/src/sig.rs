//! Declarations: the immutable description of the sorts and operators a logic offers.
//!
//! A [`Signature`] only contains *declarations*, which may be generic (`Seq<E>`,
//! `ifThenElse<S>`). Only instantiated sorts and operators exist in a [`TermPool`]
//! (`Seq<int>`, `ifThenElse<int>`); a pool instantiates declarations on demand.
//!
//! [`TermPool`]: crate::TermPool

use dale_util::symbol::Symbol;

use crate::ids::{OpDeclId, SortDeclId};
use crate::numeral::{EvalOp, Numerals};

/// A generic parameter of a declaration. Generic parameters are instantiated with sorts.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct GenParam {
    pub name: Symbol,
}

/// A sort in a declaration, which may mention the generic parameters of the declaration.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SortPat {
    /// The i-th generic parameter.
    Param(u32),
    /// A declared sort applied to arguments (none for a non-generic sort).
    Inst {
        decl: SortDeclId,
        args: Vec<SortPat>,
    },
}

impl SortPat {
    /// A non-generic sort.
    pub fn simple(decl: SortDeclId) -> Self {
        SortPat::Inst {
            decl,
            args: Vec::new(),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SortKind {
    Normal,
    /// `\top`: the one sort every sort is a subsort of.
    Top,
    /// `\formula`: the sort of formulas.
    Formula,
}

#[derive(Clone, Debug)]
pub struct SortDecl {
    pub name: Symbol,
    pub kind: SortKind,
    pub params: Vec<GenParam>,
    /// The direct supersort, if any besides the top sort; it may use the parameters of this
    /// declaration. Every sort is implicitly a subsort of the top sort, and the hierarchy is a
    /// tree.
    pub extends: Option<SortPat>,
}

impl SortDecl {
    pub fn new(name: Symbol) -> Self {
        Self {
            name,
            kind: SortKind::Normal,
            params: Vec::new(),
            extends: None,
        }
    }
}

/// The kind of a meta argument of an operator (`\meta NUMBER`). Meta arguments are part of the
/// operator, not subterms: `var<int>(0)` and `var<int>(1)` are different operators.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MetaKind {
    /// A `u64`.
    Nat,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum MetaValue {
    Nat(u64),
}

impl MetaValue {
    pub fn kind(self) -> MetaKind {
        match self {
            MetaValue::Nat(_) => MetaKind::Nat,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OpKind {
    Normal,
    /// The bound variable operator (`var<S>(NUMBER) -> S`): one sort parameter, one `Nat` meta
    /// argument (the de Bruijn index; 0 is the closest enclosing binder), no subterms.
    BoundVar,
    /// The operator of the Skolem constants that rules make with `\skolemVar`
    /// (`skolem<S>(NUMBER, NUMBER) -> S`, see [`OpDecl::skolem`]): one sort parameter, two `Nat`
    /// meta arguments, no subterms. The meta arguments identify the constant on its proof branch:
    /// the depth of the node the rule was applied to and the number of the Skolem schema variable
    /// in the rule. `definitional` constants (`\skolemVar[definitional]`) abbreviate a term
    /// through an equation; the term order puts them below everything but literals.
    Skolem {
        definitional: bool,
    },
    /// The substitution operator (`\subst subst<S, T>{S: 1}(S, T) -> T`): two sort parameters,
    /// no meta arguments, a term of sort `S` and a body of sort `T` that binds a variable of sort
    /// `S`. `subst(t, b)` stands for `b` with its bound variable replaced by `t`. Rule templates
    /// evaluate it while they are instantiated ([`TermPool::eval_subst`](crate::TermPool::eval_subst)),
    /// as KeY's taclet application does; elsewhere (problems, patterns) it is an ordinary
    /// operator.
    Subst,
    /// The operator that exchanges two bound variables (`\swapBound swap<T>(NUMBER, NUMBER, T)
    /// -> T`): one sort parameter, two `Nat` meta arguments `i` and `j`, one argument of that
    /// sort, no binder. `swap(i, j, b)` stands for `b` with the de Bruijn indices `i` and `j`
    /// (counted from outside `b`) exchanged; `swap(0, 1, phi)` below two binders is `phi` with
    /// the two binders swapped (KeY's `swapQuantifiers`). Rule templates evaluate it while they
    /// are instantiated ([`TermPool::eval_swap`](crate::TermPool::eval_swap)), as `\subst`;
    /// elsewhere it is an ordinary operator.
    SwapBound,
    /// An operator that rule templates evaluate on number literals (`\eval(add) lit_add(int,
    /// int) -> int`, KeY's `#add`): two arguments, no generic or meta arguments, no binder. A
    /// template builds its value instead ([`TermPool::eval_op`](crate::TermPool::eval_op), see
    /// [`crate::numeral`]); elsewhere it is an ordinary operator.
    Eval(EvalOp),
}

/// Which Skolem constant an operator of kind [`OpKind::Skolem`] is.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct SkolemId {
    pub definitional: bool,
    /// The depth of the proof node the rule that made the constant was applied to. Depths grow
    /// strictly along a branch, and one rule is applied per node, so `(depth, index)` is fresh on
    /// the branch. Sibling branches reuse identities, which is harmless: they are independent.
    pub depth: u64,
    /// The number of the Skolem schema variable among those of the rule (declaration order).
    pub index: u64,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct OpFlags {
    pub rigid: bool,
    pub unique: bool,
    pub skolem: bool,
}

/// An operator that binds a variable (`all<S>{S: 0}(Formula)`): the variable has sort
/// `var_sort` and is bound in the subterms at the indices `args` (strictly increasing, below 64).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Binding {
    pub args: Vec<u32>,
    pub var_sort: SortPat,
}

impl Binding {
    /// A variable of sort `var_sort` bound in the one subterm `arg`.
    pub fn one(arg: u32, var_sort: SortPat) -> Self {
        Self {
            args: vec![arg],
            var_sort,
        }
    }

    /// Bit `i` is set iff argument `i` is bound.
    pub fn mask(&self) -> u64 {
        self.args.iter().fold(0, |m, a| m | 1 << a)
    }
}

/// Whether argument `i` is bound according to the binding mask `mask` (see [`Binding::mask`]).
#[inline]
pub fn binds_arg(mask: u64, i: usize) -> bool {
    i < 64 && mask >> i & 1 == 1
}

#[derive(Clone, Debug)]
pub struct OpDecl {
    pub name: Symbol,
    pub kind: OpKind,
    pub flags: OpFlags,
    pub generics: Vec<GenParam>,
    pub meta: Vec<MetaKind>,
    /// The sorts of the subterms; their number is the arity.
    pub args: Vec<SortPat>,
    pub result: SortPat,
    pub bind: Option<Binding>,
}

impl OpDecl {
    /// The Skolem operator `name<S>(NUMBER, NUMBER) -> S` (rigid), of kind
    /// [`OpKind::Skolem`]. A signature has at most one per value of `definitional`; loaders add
    /// both, so that any rule can use `\skolemVar`.
    pub fn skolem(name: Symbol, definitional: bool) -> Self {
        let mut d = OpDecl::new(name, Vec::new(), SortPat::Param(0));
        d.kind = OpKind::Skolem { definitional };
        d.flags.rigid = true;
        d.generics = vec![GenParam { name }];
        d.meta = vec![MetaKind::Nat, MetaKind::Nat];
        d
    }

    pub fn new(name: Symbol, args: Vec<SortPat>, result: SortPat) -> Self {
        Self {
            name,
            kind: OpKind::Normal,
            flags: OpFlags::default(),
            generics: Vec::new(),
            meta: Vec::new(),
            args,
            result,
            bind: None,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SigError {
    TopRedeclared,
    FormulaRedeclared,
    MissingTop,
    MissingFormula,
    /// `\top` and `\formula` sorts cannot be generic or extend anything.
    SpecialSortShape(Symbol),
    /// A pattern mentions a sort declared later (or itself), an unknown parameter, a parameter
    /// of the wrong kind, or applies a sort to the wrong number or kind of arguments.
    BadSortPattern(Symbol),
    /// A binding for an argument that does not exist, of no argument, of an argument twice or
    /// out of order, or of an argument at position 64 or above.
    BindingOutOfRange(Symbol),
    /// A bound variable operator that does not have the required shape.
    BadBoundVar(Symbol),
    /// A Skolem operator that does not have the shape of [`OpDecl::skolem`].
    BadSkolem(Symbol),
    /// A substitution operator that does not have the shape of [`OpKind::Subst`].
    BadSubst(Symbol),
    /// An operator that does not have the shape of [`OpKind::SwapBound`].
    BadSwapBound(Symbol),
    /// An evaluated operator that does not have the shape of [`OpKind::Eval`].
    BadEval(Symbol),
}

/// The declarations of a logic. Built with a [`SignatureBuilder`], immutable afterwards.
#[derive(Debug)]
pub struct Signature {
    sorts: Vec<SortDecl>,
    ops: Vec<OpDecl>,
    top: SortDeclId,
    formula: SortDeclId,
    numerals: Option<Numerals>,
}

impl Signature {
    /// The operators of number literals, if the loader set them ([`set_numerals`](Self::set_numerals)).
    pub fn numerals(&self) -> Option<&Numerals> {
        self.numerals.as_ref()
    }

    /// Says which operators build number literals (see [`crate::numeral`]). Called by the loader
    /// before the signature is shared.
    pub fn set_numerals(&mut self, n: Numerals) {
        self.numerals = Some(n);
    }

    pub fn sort_decl(&self, id: SortDeclId) -> &SortDecl {
        &self.sorts[id.index()]
    }

    pub fn op_decl(&self, id: OpDeclId) -> &OpDecl {
        &self.ops[id.index()]
    }

    pub fn top(&self) -> SortDeclId {
        self.top
    }

    pub fn formula(&self) -> SortDeclId {
        self.formula
    }

    pub fn sort_decls(&self) -> impl Iterator<Item = (SortDeclId, &SortDecl)> {
        self.sorts
            .iter()
            .enumerate()
            .map(|(i, d)| (SortDeclId::from_u32(i as u32), d))
    }

    pub fn op_decls(&self) -> impl Iterator<Item = (OpDeclId, &OpDecl)> {
        self.ops
            .iter()
            .enumerate()
            .map(|(i, d)| (OpDeclId::from_u32(i as u32), d))
    }

    /// The first declared bound variable operator, if any.
    pub fn bound_var(&self) -> Option<OpDeclId> {
        self.op_decls()
            .find(|(_, d)| d.kind == OpKind::BoundVar)
            .map(|(id, _)| id)
    }

    /// The Skolem operator of the given kind, if declared (there is at most one of each).
    pub fn skolem(&self, definitional: bool) -> Option<OpDeclId> {
        self.op_decls()
            .find(|(_, d)| d.kind == OpKind::Skolem { definitional })
            .map(|(id, _)| id)
    }
}

#[derive(Default)]
pub struct SignatureBuilder {
    sorts: Vec<SortDecl>,
    ops: Vec<OpDecl>,
    top: Option<SortDeclId>,
    formula: Option<SortDeclId>,
}

impl SignatureBuilder {
    pub fn new() -> Self {
        Self::default()
    }

    /// Declares a sort. Sorts can only refer to sorts declared before them, which keeps the
    /// hierarchy free of cycles.
    pub fn add_sort(&mut self, decl: SortDecl) -> Result<SortDeclId, SigError> {
        let id = SortDeclId::from_u32(self.sorts.len() as u32);
        match decl.kind {
            SortKind::Normal => {}
            SortKind::Top | SortKind::Formula => {
                if !decl.params.is_empty() || decl.extends.is_some() {
                    return Err(SigError::SpecialSortShape(decl.name));
                }
                let slot = if decl.kind == SortKind::Top {
                    (&mut self.top, SigError::TopRedeclared)
                } else {
                    (&mut self.formula, SigError::FormulaRedeclared)
                };
                if slot.0.is_some() {
                    return Err(slot.1);
                }
                *slot.0 = Some(id);
            }
        }
        if let Some(e) = &decl.extends {
            self.check_pat(decl.name, e, decl.params.len())?;
        }
        self.sorts.push(decl);
        Ok(id)
    }

    /// Declares an operator.
    pub fn add_op(&mut self, decl: OpDecl) -> Result<OpDeclId, SigError> {
        let n = decl.generics.len();
        for a in decl.args.iter().chain([&decl.result]) {
            self.check_pat(decl.name, a, n)?;
        }
        if let Some(b) = &decl.bind {
            let ordered = b.args.windows(2).all(|w| w[0] < w[1]);
            let in_range = b
                .args
                .iter()
                .all(|&a| (a as usize) < decl.args.len() && a < 64);
            if b.args.is_empty() || !ordered || !in_range {
                return Err(SigError::BindingOutOfRange(decl.name));
            }
            self.check_pat(decl.name, &b.var_sort, n)?;
        }
        if decl.kind == OpKind::BoundVar {
            let ok = decl.generics.len() == 1
                && decl.meta == [MetaKind::Nat]
                && decl.args.is_empty()
                && decl.result == SortPat::Param(0)
                && decl.bind.is_none();
            if !ok {
                return Err(SigError::BadBoundVar(decl.name));
            }
        }
        if decl.kind == OpKind::Subst {
            let ok = decl.generics.len() == 2
                && decl.meta.is_empty()
                && decl.args == [SortPat::Param(0), SortPat::Param(1)]
                && decl.result == SortPat::Param(1)
                && decl.bind
                    == Some(Binding {
                        args: vec![1],
                        var_sort: SortPat::Param(0),
                    });
            if !ok {
                return Err(SigError::BadSubst(decl.name));
            }
        }
        if decl.kind == OpKind::SwapBound {
            let ok = decl.generics.len() == 1
                && decl.meta == [MetaKind::Nat, MetaKind::Nat]
                && decl.args == [SortPat::Param(0)]
                && decl.result == SortPat::Param(0)
                && decl.bind.is_none();
            if !ok {
                return Err(SigError::BadSwapBound(decl.name));
            }
        }
        if let OpKind::Eval(_) = decl.kind {
            let ok = decl.generics.is_empty()
                && decl.meta.is_empty()
                && decl.args.len() == 2
                && decl.bind.is_none();
            if !ok {
                return Err(SigError::BadEval(decl.name));
            }
        }
        if let OpKind::Skolem { definitional } = decl.kind {
            let ok = decl.generics.len() == 1
                && decl.meta == [MetaKind::Nat, MetaKind::Nat]
                && decl.args.is_empty()
                && decl.result == SortPat::Param(0)
                && decl.bind.is_none()
                && decl.flags.rigid
                && !decl.flags.unique;
            let taken = self
                .ops
                .iter()
                .any(|d| d.kind == OpKind::Skolem { definitional });
            if !ok || taken {
                return Err(SigError::BadSkolem(decl.name));
            }
        }
        let id = OpDeclId::from_u32(self.ops.len() as u32);
        self.ops.push(decl);
        Ok(id)
    }

    /// The sort of a predicate: formulas. Fails if no formula sort has been declared yet.
    pub fn formula_pat(&self) -> Result<SortPat, SigError> {
        self.formula
            .map(SortPat::simple)
            .ok_or(SigError::MissingFormula)
    }

    pub fn finish(self) -> Result<Signature, SigError> {
        Ok(Signature {
            top: self.top.ok_or(SigError::MissingTop)?,
            formula: self.formula.ok_or(SigError::MissingFormula)?,
            sorts: self.sorts,
            ops: self.ops,
            numerals: None,
        })
    }

    /// Checks a sort pattern of a declaration with `params` generic parameters.
    fn check_pat(&self, name: Symbol, pat: &SortPat, params: usize) -> Result<(), SigError> {
        let bad = || SigError::BadSortPattern(name);
        match pat {
            SortPat::Param(i) if (*i as usize) < params => Ok(()),
            SortPat::Param(_) => Err(bad()),
            SortPat::Inst { decl, args } => {
                let d = self.sorts.get(decl.index()).ok_or_else(bad)?;
                if d.params.len() != args.len() {
                    return Err(bad());
                }
                args.iter()
                    .try_for_each(|a| self.check_pat(name, a, params))
            }
        }
    }
}
