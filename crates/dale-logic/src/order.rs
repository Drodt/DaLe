//! The term order: a lexicographic path ordering (LPO) over a total precedence of the operators,
//! after KeY's `LexPathOrdering`. The strategy uses it to orient equations and to apply them only
//! in the decreasing direction.
//!
//! # The precedence
//!
//! Two operators are the same symbol if they instantiate the same declaration with the same meta
//! arguments; generic arguments do not count, so `ifThenElse<int>` and `ifThenElse<bool>` are one
//! symbol (as in KeY). Different symbols are compared by these criteria, in order:
//!
//! 1. The *literal class*: operators that a theory declares in `\literal` are smaller than all
//!    others; among themselves they are ordered by [`TermOrder::new`]'s list.
//!    Definitional Skolem constants (`\skolemVar[definitional]`, [`OpKind::Skolem`]) come next:
//!    smaller than all other operators, and among themselves the newest (largest
//!    [`SkolemId`](crate::SkolemId)) is smallest, as in KeY. A definition `t = sk` added by a
//!    rule thus orients from `t` to `sk`, also in chains of definitions, and a new constant never
//!    changes how two older terms compare. Other Skolem constants follow the remaining criteria
//!    like any constant (their names start with a backslash; then the oldest is smallest).
//! 2. Bound variables are greater than all other operators.
//! 3. The sort of the terms: the sorts that a theory declares in `\sort` are smaller than all
//!    others, ordered by the list; the others by depth in the sort hierarchy, deeper (more
//!    specific) being smaller. The top sort and the formula sort have depth 0.
//! 4. Unique functions are smaller.
//! 5. Smaller arity is smaller.
//! 6. The name (a rank given to [`TermOrder::new`]), then the declaration, then the meta
//!    arguments (for bound variables: the de Bruijn index).
//!
//! Since the precedence is total on symbols, the LPO is total on terms up to symbols that only
//! differ in their generic arguments.
//!
//! # The LPO
//!
//! `a = f(a1..an)` is greater than `b = g(b1..bm)` if some `ai >= b`; or if `f` and `g` are the
//! same symbol, `(a1..an)` is lexicographically greater than `(b1..bm)` and `a` is greater than
//! every `bi` (`i >= 1`, as in KeY; `b1` is covered by the other cases); or if `f` is greater than
//! `g` and `a` is greater than every `bi`. Terms that none of this orders are incomparable.

use std::cmp::Ordering;

use dale_util::hash::FxMap;

use crate::ids::{OpDeclId, SortDeclId, SortIdx, TermIdx};
use crate::pool::TermPool;
use crate::sig::{MetaValue, OpKind, Signature, SortKind, SortPat};

/// Where a sort is in the order of sorts (criterion 3).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum SortRank {
    /// Declared in `\sort`, with its position.
    Declared(u32),
    /// Not declared; the depth in the sort hierarchy.
    Depth(u32),
}

impl SortRank {
    fn cmp(self, o: SortRank) -> Ordering {
        match (self, o) {
            (SortRank::Declared(x), SortRank::Declared(y)) => x.cmp(&y),
            (SortRank::Declared(_), SortRank::Depth(_)) => Ordering::Less,
            (SortRank::Depth(_), SortRank::Declared(_)) => Ordering::Greater,
            // deeper is smaller
            (SortRank::Depth(x), SortRank::Depth(y)) => y.cmp(&x),
        }
    }
}

/// What the precedence needs of an operator declaration.
#[derive(Clone, Copy, Debug)]
struct OpKey {
    literal: Option<u32>,
    /// The operator of the definitional Skolem constants.
    def_skolem: bool,
    var: bool,
    unique: bool,
    arity: u32,
    name: u32,
}

/// The term order of a signature (see the module docs).
#[derive(Clone, Debug)]
pub struct TermOrder {
    ops: Vec<OpKey>,
    sorts: Vec<SortRank>,
}

impl TermOrder {
    /// The order of `sig`. `literals` are the operators of the literal class, smallest first;
    /// `sorts` the declared sorts, smallest first. `op_names[i]` is the rank of the name of the
    /// `i`-th operator declaration among all names (equal names, equal ranks).
    pub fn new(
        sig: &Signature,
        literals: &[OpDeclId],
        sorts: &[SortDeclId],
        op_names: &[u32],
    ) -> TermOrder {
        let mut lit = FxMap::default();
        for (i, o) in literals.iter().enumerate() {
            lit.insert(*o, i as u32);
        }
        let ops = sig
            .op_decls()
            .map(|(id, d)| OpKey {
                literal: lit.get(&id).copied(),
                def_skolem: d.kind == OpKind::Skolem { definitional: true },
                var: d.kind == OpKind::BoundVar,
                unique: d.flags.unique,
                arity: d.args.len() as u32,
                name: op_names.get(id.index()).copied().unwrap_or(u32::MAX),
            })
            .collect();
        // depths: a sort is added after the sort it extends
        let mut depth: Vec<u32> = Vec::new();
        for (_, d) in sig.sort_decls() {
            let k = match d.kind {
                SortKind::Top | SortKind::Formula => 0,
                SortKind::Normal => match &d.extends {
                    Some(SortPat::Inst { decl, .. }) => {
                        depth.get(decl.index()).copied().unwrap_or(0) + 1
                    }
                    _ => 1,
                },
            };
            depth.push(k);
        }
        let mut ranks: Vec<SortRank> = depth.into_iter().map(SortRank::Depth).collect();
        for (i, s) in sorts.iter().enumerate() {
            ranks[s.index()] = SortRank::Declared(i as u32);
        }
        TermOrder { ops, sorts: ranks }
    }

    /// The order without declarations, names ranked by declaration (for tests).
    pub fn plain(sig: &Signature) -> TermOrder {
        let names: Vec<u32> = (0..sig.op_decls().count() as u32).collect();
        TermOrder::new(sig, &[], &[], &names)
    }

    /// Compares two terms of `pool`; `None` if they are incomparable.
    pub fn compare(&self, pool: &TermPool, a: TermIdx, b: TermIdx) -> Option<Ordering> {
        let mut l = Lpo {
            order: self,
            pool,
            memo: FxMap::default(),
        };
        match l.cmp(a, b) {
            R::Lt => Some(Ordering::Less),
            R::Eq => Some(Ordering::Equal),
            R::Gt => Some(Ordering::Greater),
            R::Unc => None,
        }
    }

    /// `a` is smaller than `b`.
    pub fn less(&self, pool: &TermPool, a: TermIdx, b: TermIdx) -> bool {
        self.compare(pool, a, b) == Some(Ordering::Less)
    }

    /// Compares the top symbols of two terms (the precedence).
    pub fn precedence(&self, pool: &TermPool, a: TermIdx, b: TermIdx) -> Ordering {
        let (ta, tb) = (&pool[a], &pool[b]);
        let (oa, ob) = (&pool[ta.op()], &pool[tb.op()]);
        if oa.decl() == ob.decl() && oa.meta() == ob.meta() {
            return Ordering::Equal;
        }
        let (ka, kb) = (self.ops[oa.decl().index()], self.ops[ob.decl().index()]);
        let by_literal = match (ka.literal, kb.literal) {
            (Some(x), Some(y)) => x.cmp(&y),
            (Some(_), None) => Ordering::Less,
            (None, Some(_)) => Ordering::Greater,
            (None, None) => Ordering::Equal,
        };
        if by_literal != Ordering::Equal {
            return by_literal;
        }
        // definitional Skolem constants: below all other non-literals, the newest smallest
        match (ka.def_skolem, kb.def_skolem) {
            (true, true) => return cmp_meta(ob.meta(), oa.meta()),
            (true, false) => return Ordering::Less,
            (false, true) => return Ordering::Greater,
            (false, false) => {}
        }
        by_literal
            // a bound variable is greater
            .then(ka.var.cmp(&kb.var))
            .then_with(|| {
                self.sort_rank(pool, ta.sort())
                    .cmp(self.sort_rank(pool, tb.sort()))
            })
            // a unique function is smaller
            .then(kb.unique.cmp(&ka.unique))
            .then(ka.arity.cmp(&kb.arity))
            .then(ka.name.cmp(&kb.name))
            .then(oa.decl().cmp(&ob.decl()))
            .then_with(|| cmp_meta(oa.meta(), ob.meta()))
    }

    /// Compares the top symbols of two terms by when they were introduced, as KeY's
    /// `introductionTime` in its arithmetic orders: a definitional Skolem constant is newer than
    /// every other symbol, and the newer one is smaller. `Equal` if neither is one, or both the
    /// same.
    pub fn def_skolem_cmp(&self, pool: &TermPool, a: TermIdx, b: TermIdx) -> Ordering {
        let (oa, ob) = (&pool[pool[a].op()], &pool[pool[b].op()]);
        let (ka, kb) = (self.ops[oa.decl().index()], self.ops[ob.decl().index()]);
        match (ka.def_skolem, kb.def_skolem) {
            (true, true) => cmp_meta(ob.meta(), oa.meta()),
            (true, false) => Ordering::Less,
            (false, true) => Ordering::Greater,
            (false, false) => Ordering::Equal,
        }
    }

    fn sort_rank(&self, pool: &TermPool, s: SortIdx) -> SortRank {
        self.sorts
            .get(pool[s].decl().index())
            .copied()
            .unwrap_or(SortRank::Depth(1))
    }
}

fn cmp_meta(a: &[MetaValue], b: &[MetaValue]) -> Ordering {
    let key = |m: &MetaValue| match m {
        MetaValue::Nat(n) => *n,
    };
    a.iter().map(key).cmp(b.iter().map(key))
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum R {
    Lt,
    Eq,
    Gt,
    Unc,
}

/// One comparison, with a memo over the pairs of subterms (the recursion visits the pairs of the
/// two term DAGs, which share a lot).
struct Lpo<'a> {
    order: &'a TermOrder,
    pool: &'a TermPool,
    memo: FxMap<(TermIdx, TermIdx), R>,
}

impl Lpo<'_> {
    fn cmp(&mut self, a: TermIdx, b: TermIdx) -> R {
        if a == b {
            return R::Eq;
        }
        if let Some(r) = self.memo.get(&(a, b)) {
            return *r;
        }
        let r = self.cmp_uncached(a, b);
        self.memo.insert((a, b), r);
        r
    }

    fn cmp_uncached(&mut self, a: TermIdx, b: TermIdx) -> R {
        if self.one_sub_geq(a, b) {
            return R::Gt;
        }
        if self.one_sub_geq(b, a) {
            return R::Lt;
        }
        let prec = self.order.precedence(self.pool, a, b);
        if prec == Ordering::Equal {
            match self.lex(a, b) {
                R::Eq => return R::Eq,
                R::Gt if self.greater_than_subs(a, b, 1) => return R::Gt,
                R::Lt if self.greater_than_subs(b, a, 1) => return R::Lt,
                _ => {}
            }
        }
        if prec == Ordering::Greater {
            if self.greater_than_subs(a, b, 0) {
                return R::Gt;
            }
        } else if self.greater_than_subs(b, a, 0) {
            return R::Lt;
        }
        R::Unc
    }

    /// Some argument of `a` is greater than or equal to `b`.
    fn one_sub_geq(&mut self, a: TermIdx, b: TermIdx) -> bool {
        let pool = self.pool;
        pool.subs_of(a)
            .iter()
            .any(|&s| matches!(self.cmp(s, b), R::Gt | R::Eq))
    }

    /// `a` is greater than the arguments of `b` from `first` on.
    fn greater_than_subs(&mut self, a: TermIdx, b: TermIdx, first: usize) -> bool {
        let pool = self.pool;
        pool.subs_of(b)
            .iter()
            .skip(first)
            .all(|&s| self.cmp(a, s) == R::Gt)
    }

    /// The arguments, lexicographically; a proper prefix is smaller.
    fn lex(&mut self, a: TermIdx, b: TermIdx) -> R {
        let pool = self.pool;
        let (xs, ys) = (pool.subs_of(a), pool.subs_of(b));
        for (&x, &y) in xs.iter().zip(ys) {
            let r = self.cmp(x, y);
            if r != R::Eq {
                return r;
            }
        }
        match xs.len().cmp(&ys.len()) {
            Ordering::Less => R::Lt,
            Ordering::Equal => R::Eq,
            Ordering::Greater => R::Gt,
        }
    }
}
