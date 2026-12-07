//! Trigger selection for quantifier instantiation (step 3 of the gamma plan), after KeY's
//! `TriggersSet` (`key.core/.../strategy/quantifierHeuristics/TriggersSet.java`).
//!
//! A *trigger* of a universally quantified formula is a subterm of its matrix that mentions
//! quantified variables: matching it against the terms of a goal yields instances for them. The
//! selection only reads the formula, and the operators only through their roles in the theories'
//! `\triggers` blocks ([`TriggerDecls`]), so no operator is known here by name:
//!
//! 1. The prefix of quantifiers (`\quantifiers`) is stripped; the formula must start with a
//!    universal one. The matrix is split into clauses (`\conjunction`), and only the clauses that
//!    mention the first (outermost) variable are searched, since each step instantiates that one.
//! 2. A clause is split into literals (`\disjunction`). A literal with a term that has branches
//!    (`\branches`) is read once per branch, and once as it is; a negation (`\negation`) on top of
//!    a literal is stripped.
//! 3. In each literal the search runs bottom-up: a term becomes a trigger if it mentions a
//!    quantified variable, is no bound variable and not `\opaque`, and none of its arguments
//!    already holds a trigger that binds all the universal variables the term mentions. A
//!    `\forbidden` term is never one (the search goes on to the term around it), and a term at a
//!    `\preferEnclosing` position is one, but so is the term around it.
//! 4. A trigger that binds every universal variable of its clause is a *uni-trigger*. The others
//!    are *elements*; every minimal set of elements of a clause that together bind all its
//!    universal variables is a *multi-trigger*.
//!
//! Not taken over from KeY: the loop test (`UniTrigger.passedLoopTest`), which never rejects
//! anything (see the gamma analysis); the triggers the theories derive or provide as a fallback
//! (`provideTriggers`, `fallbackTriggers`), which need theory hooks.
//!
//! Variables are de Bruijn indices: a term of the matrix (not below a binder of the matrix)
//! mentions the variable of the `i`-th quantifier of a prefix of `n` (0 the outermost) as index
//! `n - 1 - i`. Sets of variables are masks of those indices ([`TriggerSet::universal`]); the
//! search does not descend into the bound arguments of binders in the matrix.

use dale_logic::{OpDeclId, TermIdx, TermPool};
use dale_theory::TriggerDecls;

use crate::arith::ArithOps;
use crate::hash::FxMap;

pub(crate) const UNIVERSAL: u16 = 1;
pub(crate) const EXISTENTIAL: u16 = 1 << 1;
pub(crate) const CONJUNCTION: u16 = 1 << 2;
pub(crate) const DISJUNCTION: u16 = 1 << 3;
pub(crate) const NEGATION: u16 = 1 << 4;
const FORBIDDEN: u16 = 1 << 5;
const OPAQUE: u16 = 1 << 6;
pub(crate) const TRUTH: u16 = 1 << 7;
pub(crate) const FALSITY: u16 = 1 << 8;
pub(crate) const EQUALITY: u16 = 1 << 9;

/// The most variables a prefix may have: masks are exact below this many.
const MAX_VARS: u32 = 62;

/// The roles of the operators ([`TriggerDecls`]), for lookup.
#[derive(Clone, Debug, Default)]
pub struct TriggerOps {
    flags: FxMap<OpDeclId, u16>,
    /// `\preferEnclosing`: the positions (`None`: all).
    prefer: FxMap<OpDeclId, Option<Box<[u32]>>>,
    /// `\branches`: the positions of the branches.
    branches: FxMap<OpDeclId, Box<[u32]>>,
    /// The arithmetic roles.
    pub(crate) arith: ArithOps,
}

impl TriggerOps {
    pub fn new(d: &TriggerDecls) -> Self {
        let mut flags: FxMap<OpDeclId, u16> = FxMap::default();
        for (list, f) in [
            (&d.universal, UNIVERSAL),
            (&d.existential, EXISTENTIAL),
            (&d.conjunction, CONJUNCTION),
            (&d.disjunction, DISJUNCTION),
            (&d.negation, NEGATION),
            (&d.forbidden, FORBIDDEN),
            (&d.opaque, OPAQUE),
            (&d.truth, TRUTH),
            (&d.falsity, FALSITY),
            (&d.equality, EQUALITY),
        ] {
            for &o in list {
                *flags.entry(o).or_default() |= f;
            }
        }
        TriggerOps {
            flags,
            prefer: d.prefer_enclosing.iter().cloned().collect(),
            branches: d.branches.iter().cloned().collect(),
            arith: ArithOps::new(d),
        }
    }

    /// Whether the operator of `t` has one of the roles `f`.
    pub(crate) fn has(&self, pool: &TermPool, t: TermIdx, f: u16) -> bool {
        self.flags.get(&decl(pool, t)).is_some_and(|&g| g & f != 0)
    }
}

fn decl(pool: &TermPool, t: TermIdx) -> OpDeclId {
    pool[pool.op_of(t)].decl()
}

/// A trigger term with the variables it binds.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct UniTrigger {
    /// A term of the matrix, or of a literal read with a branch ([`TriggerOps`]).
    pub term: TermIdx,
    /// The universal variables of its clause it mentions.
    pub vars: u64,
    /// It also mentions existential variables of the prefix, so it is only matched two-sidedly,
    /// against terms of other quantified formulas (KeY's `NEEDS_UNIFY`; see the `matching`
    /// module).
    pub needs_unify: bool,
}

/// A trigger of a quantified formula.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Trigger {
    /// Binds every universal variable of its clause.
    Uni(UniTrigger),
    /// Elements that together bind every universal variable of the clause, none of them
    /// superfluous.
    Multi {
        elements: Vec<UniTrigger>,
        /// The universal variables of the clause.
        vars: u64,
    },
}

/// The triggers of a universally quantified formula ([`select`]).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TriggerSet {
    /// The number of quantifiers of the prefix.
    pub prefix: u32,
    /// The universal variables of the prefix (bit `n - 1 - i` for the `i`-th quantifier).
    pub universal: u64,
    /// The formula without its prefix.
    pub matrix: TermIdx,
    /// In the order they were found: clause by clause, literal by literal, each clause's
    /// multi-triggers after its uni-triggers.
    pub triggers: Vec<Trigger>,
}

impl TriggerSet {
    /// The variable each step instantiates: the outermost one.
    pub fn first_var(&self) -> u64 {
        1 << (self.prefix - 1)
    }
}

/// The triggers of `formula`, if it starts with a universal quantifier (and its prefix has at
/// most 62 variables). Terms for literals read with a branch are made in `pool`.
pub fn select(pool: &mut TermPool, ops: &TriggerOps, formula: TermIdx) -> Option<TriggerSet> {
    if !ops.has(pool, formula, UNIVERSAL) {
        return None;
    }
    // the prefix
    let mut universal_from_top: Vec<bool> = Vec::new();
    let mut matrix = formula;
    while ops.has(pool, matrix, UNIVERSAL | EXISTENTIAL) && pool[pool.op_of(matrix)].binds(0) {
        universal_from_top.push(ops.has(pool, matrix, UNIVERSAL));
        matrix = pool.subs_of(matrix)[0];
    }
    let n = universal_from_top.len() as u32;
    if n > MAX_VARS {
        return None;
    }
    let universal = universal_from_top
        .iter()
        .enumerate()
        .filter(|(_, u)| **u)
        .fold(0u64, |m, (i, _)| m | 1 << (n - 1 - i as u32));
    let prefix_mask = if n == 64 { u64::MAX } else { (1u64 << n) - 1 };
    let mut set = TriggerSet {
        prefix: n,
        universal,
        matrix,
        triggers: Vec::new(),
    };
    let first = set.first_var();
    let mut clauses = Vec::new();
    flatten(pool, ops, matrix, CONJUNCTION, &mut clauses);
    for clause in clauses {
        let clause_vars = pool[clause].free_mask() & universal;
        if clause_vars & first == 0 {
            continue;
        }
        let mut finder = ClauseFinder {
            ops,
            prefix_mask,
            clause_vars,
            elements: Vec::new(),
            found: &mut set.triggers,
        };
        let mut disjuncts = Vec::new();
        flatten(pool, ops, clause, DISJUNCTION, &mut disjuncts);
        for d in disjuncts {
            for lit in expand_branches(pool, ops, d) {
                let lit = if ops.has(pool, lit, NEGATION) {
                    pool.subs_of(lit)[0]
                } else {
                    lit
                };
                finder.search(pool, lit, None);
            }
        }
        finder.covering_multi_triggers();
    }
    Some(set)
}

/// The operands of the nested applications of the operators with role `role` in `t`, from the
/// left (KeY's `TriggerUtils.iteratorByOperator`).
pub(crate) fn flatten(
    pool: &TermPool,
    ops: &TriggerOps,
    t: TermIdx,
    role: u16,
    out: &mut Vec<TermIdx>,
) {
    if ops.has(pool, t, role) {
        for &s in pool.subs_of(t) {
            flatten(pool, ops, s, role, out);
        }
    } else {
        out.push(t);
    }
}

/// `t` read with every choice of branches (KeY's `expandIfThenElse`): a term with branches
/// stands for each of its branches and for itself. Without branches, just `t`.
fn expand_branches(pool: &mut TermPool, ops: &TriggerOps, t: TermIdx) -> Vec<TermIdx> {
    let subs: Vec<TermIdx> = pool.subs_of(t).to_vec();
    let op = pool.op_of(t);
    let mut possible: Vec<Vec<TermIdx>> = Vec::with_capacity(subs.len());
    let mut changed = false;
    for (i, &s) in subs.iter().enumerate() {
        // nothing below a binder: its variables are not those of the prefix
        let p = if pool[op].binds(i) {
            vec![s]
        } else {
            expand_branches(pool, ops, s)
        };
        changed |= p.len() != 1 || p[0] != s;
        possible.push(p);
    }
    let mut out: Vec<TermIdx> = Vec::new();
    let push = |out: &mut Vec<TermIdx>, x: TermIdx| {
        if !out.contains(&x) {
            out.push(x);
        }
    };
    if let Some(bs) = ops.branches.get(&decl(pool, t)) {
        for &b in bs.iter() {
            for &x in &possible[b as usize] {
                push(&mut out, x);
            }
        }
    }
    if !changed {
        push(&mut out, t);
        return out;
    }
    // every combination of the arguments' readings
    let mut chosen = subs.clone();
    combine(pool, op, &possible, 0, &mut chosen, &mut |x| {
        push(&mut out, x)
    });
    out
}

fn combine(
    pool: &mut TermPool,
    op: dale_logic::OpIdx,
    possible: &[Vec<TermIdx>],
    i: usize,
    chosen: &mut Vec<TermIdx>,
    out: &mut dyn FnMut(TermIdx),
) {
    if i == possible.len() {
        // a branch has a subsort of the term it replaces, so this only fails for ill-sorted
        // declarations
        if let Ok(t) = pool.mk(op, chosen) {
            out(t);
        }
        return;
    }
    for &c in &possible[i] {
        chosen[i] = c;
        combine(pool, op, possible, i + 1, chosen, out);
    }
}

/// What the search below a term produced, for the term around it.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Search {
    /// A trigger below binds the term's universal variables.
    Satisfied,
    /// None does: the term around it is the next candidate.
    Open,
}

struct ClauseFinder<'a> {
    ops: &'a TriggerOps,
    /// All variables of the prefix.
    prefix_mask: u64,
    /// The universal variables of the clause.
    clause_vars: u64,
    elements: Vec<UniTrigger>,
    found: &'a mut Vec<Trigger>,
}

impl ClauseFinder<'_> {
    fn vars(&self, pool: &TermPool, t: TermIdx) -> u64 {
        pool[t].free_mask() & self.prefix_mask
    }

    /// KeY's `searchTriggers`: registers the smallest triggers in `t`, which is argument
    /// `enclosing.1` of `enclosing.0`.
    fn search(
        &mut self,
        pool: &TermPool,
        t: TermIdx,
        enclosing: Option<(TermIdx, usize)>,
    ) -> Search {
        let vars = self.vars(pool, t);
        let op = &pool[pool.op_of(t)];
        if vars == 0 || op.var_index().is_some() || self.ops.has(pool, t, OPAQUE) {
            return Search::Open;
        }
        let uni = vars & self.clause_vars;
        let mut satisfied = false;
        for (i, &s) in pool.subs_of(t).iter().enumerate() {
            if pool[pool.op_of(t)].binds(i) {
                continue;
            }
            let below = self.search(pool, s, Some((t, i)));
            if below == Search::Satisfied && uni & !self.vars(pool, s) == 0 {
                satisfied = true;
            }
        }
        if satisfied {
            return Search::Satisfied;
        }
        if self.ops.has(pool, t, FORBIDDEN) {
            return Search::Open;
        }
        self.register(t, vars);
        let prefer = enclosing.is_some_and(|(e, i)| {
            self.ops
                .prefer
                .get(&decl(pool, e))
                .is_some_and(|ps| ps.as_ref().is_none_or(|ps| ps.contains(&(i as u32))))
        });
        if prefer {
            Search::Open
        } else {
            Search::Satisfied
        }
    }

    fn register(&mut self, term: TermIdx, vars: u64) {
        let tr = UniTrigger {
            term,
            vars: vars & self.clause_vars,
            needs_unify: vars & !self.clause_vars != 0,
        };
        if self.clause_vars & !vars != 0 {
            if !self.elements.iter().any(|e| e.term == term) {
                self.elements.push(tr);
            }
        } else {
            let t = Trigger::Uni(tr);
            if !self.found.contains(&t) {
                self.found.push(t);
            }
        }
    }

    /// KeY's `buildCoveringMultiTriggers`: a multi-trigger for every minimal set of elements
    /// that binds the clause's universal variables.
    fn covering_multi_triggers(&mut self) {
        let mut chosen = Vec::new();
        let mut owned = Vec::new();
        let mut covers: Vec<Vec<usize>> = Vec::new();
        self.cover(self.clause_vars, &mut chosen, &mut owned, &mut covers);
        for mut c in covers {
            c.sort_unstable();
            let t = Trigger::Multi {
                elements: c.iter().map(|&i| self.elements[i].clone()).collect(),
                vars: self.clause_vars,
            };
            if !self.found.contains(&t) {
                self.found.push(t);
            }
        }
    }

    /// Extends `chosen` until it binds every variable, resolving one uncovered variable (the
    /// outermost) per step; `owned[k]` are the variables only `chosen[k]` binds. A set where a
    /// member binds nothing the others do not is never built.
    fn cover(
        &self,
        uncovered: u64,
        chosen: &mut Vec<usize>,
        owned: &mut Vec<u64>,
        out: &mut Vec<Vec<usize>>,
    ) {
        if uncovered == 0 {
            let mut c = chosen.clone();
            c.sort_unstable();
            if !out.contains(&c) {
                out.push(c);
            }
            return;
        }
        let target = 1u64 << (63 - uncovered.leading_zeros());
        for (i, e) in self.elements.iter().enumerate() {
            if e.vars & target == 0 || chosen.contains(&i) {
                continue;
            }
            let reduced: Vec<u64> = owned.iter().map(|o| o & !e.vars).collect();
            if reduced.contains(&0) {
                continue;
            }
            let saved = std::mem::replace(owned, reduced);
            owned.push(e.vars & uncovered);
            chosen.push(i);
            self.cover(uncovered & !e.vars, chosen, owned, out);
            chosen.pop();
            *owned = saved;
        }
    }
}
