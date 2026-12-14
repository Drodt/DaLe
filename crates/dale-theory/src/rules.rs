//! Lowering the `\rules` of the IR into [`Rule`]s.
//!
//! * `\schemaVar b: S`: a formula schema variable if `S` is the `\formula` sort, a term schema
//!   variable of any sort if `S` is the `\top` sort, else a term schema variable of `S` or a
//!   subsort.
//! * `\find(t)` is a term find, `\find(a ==> b)` a sequent find (at most one formula per side).
//!   A rule without `\find` (`cut`) only matches its `\assumes` and can only `\add`.
//! * Schema variables that neither `\find` nor `\assumes` mention (`cutFormula`) are free: the
//!   user or the strategy supplies them when applying the rule ([`Rule::free_svs`]).
//!   `\assumes(a1, .. ==> b1, ..)` gives one assumes pattern per formula.
//! * Subterms without schema variables become ground terms of the pool (matched by index
//!   comparison). An operator written without generic arguments matches any instantiation in a
//!   pattern (each generic parameter gets its own slot) and is inferred from its arguments in a
//!   template.
//! * `\closegoal` gives no goal templates. Each goal spec gives one template: `\replacewith(t)`
//!   for a term find, `\replacewith(a ==> b)` for a sequent find, `\add(a ==> b)`, and the label
//!   `"name":`.
//!
//! * `\sortVar S;` declares a sort variable: generic slot `i` for the `i`-th one. It can be the
//!   sort of a schema variable (`\schemaVar t: S;`, [`SortReq::Slot`]) and a whole generic
//!   argument (`all<S>(b)`); the patterns bind it, the templates use it. A schema variable's
//!   sort may also have sort variables inside (`\schemaVar p: Pair<E1, E2>;`,
//!   [`SortReq::Pat`]): it then matches terms of exactly an instance of that sort (not of a
//!   subsort), and binds the sort variables to the instance's arguments.
//! * `\skolemVar sk: S;` (`\skolemVar[definitional] ..`) declares a Skolem schema variable
//!   ([`SvKind::Skolem`]): applying the rule instantiates it with a fresh constant of sort `S`
//!   ([`dale_logic::apply_rule_at`]). It may only occur in the goal specs.
//!
//! * `\varcond(\notFreeIn(b))` says that the variable of the closest binder around `b` in the
//!   patterns does not occur in what `b` matched ([`Cond::NoFreeVar`]); `\notFreeIn(b, i)` names
//!   the `i`-th binder outwards. `b` must occur in a pattern.
//!
//! * `var(n)` is the variable of the `n`-th binder outwards in the same pattern or template (a
//!   de Bruijn index, as in problems). Its sort is the one that binder binds; `var<S>(n)` states
//!   it, and must agree. A binder written without generic arguments in a template (`exists(..)`)
//!   leaves the sort unknown, so its variables need `var<S>(n)` there.
//!
//! * Meta arguments are number literals before the other arguments, as in problems
//!   (`swap(0, 1, phi)`).
//!
//! Not supported yet (the rule is skipped with a message): sort
//! variables inside the generic arguments of terms (`len<Seq<S>>(..)`), a term in `\assumes`
//! or `\add`.

use dale_util::hash::FxMap;
use std::sync::Arc;

use dale_logic::Side;
use dale_logic::{
    Cond, GenPat, GenTmpl, GoalTemplate, MetaKind, MetaPat, MetaValue, OpDeclId, OpKind, PatId,
    Replace, Rule, RuleBuilder, Signature, SortDeclId, SortIdx, SortPat, SortReq, SvId, SvKind,
    TermIdx, TermPool, TmplId, binds_arg,
};
use dale_syn::Parsed;
use dale_syn::ir::{
    self, DefId, DefKind, GoalSpecs, ItemKind, Res, SchemaVarKind, SortRef, Span, Term, TermKind,
    TermOrSeq,
};
use dale_util::symbol::Symbol;

use crate::{Diag, sig::items};

/// What the strategy needs to know about a rule besides its patterns.
#[derive(Clone, Debug)]
pub struct RuleInfo {
    pub name: Symbol,
    pub display_name: Option<Symbol>,
    /// The rulesets the rule belongs to (the last segment of each `\rulesets(..)` path). Ruleset
    /// arguments are not lowered yet.
    pub rule_sets: Vec<Symbol>,
    /// The IR declaration, e.g. to find its ruleset references again. Its `schema_vars[i]` is
    /// the rule's `SvId(i)`.
    pub def: DefId,
    pub span: Span,
}

pub(crate) fn lower_rules(
    parsed: &Parsed,
    sig: &Arc<Signature>,
    pool: &mut TermPool,
    sorts: &FxMap<DefId, SortDeclId>,
    ops: &FxMap<DefId, OpDeclId>,
) -> (Vec<Rule>, Vec<RuleInfo>, Vec<Diag>) {
    let mut rules = Vec::new();
    let mut info = Vec::new();
    let mut skipped = Vec::new();
    for item in items(parsed) {
        let ItemKind::Rules(rs) = item.kind else {
            continue;
        };
        for r in rs {
            let mut l = RuleLower {
                sig,
                pool: &mut *pool,
                sorts,
                ops,
                b: RuleBuilder::new(sig.clone(), r.name.name),
                svs: FxMap::default(),
                // the `\sortVar`s take the first generic slots
                sort_vars: r
                    .sort_vars
                    .iter()
                    .enumerate()
                    .map(|(i, p)| (p.param.id, i as u32))
                    .collect(),
                slots: r.sort_vars.len() as u32,
                binders: Vec::new(),
            };
            match l.rule(r) {
                Ok(rule) => {
                    rules.push(rule);
                    info.push(RuleInfo {
                        name: r.name.name,
                        display_name: r.display_name.map(|d| d.name),
                        rule_sets: r
                            .rule_sets
                            .map(|(_, refs)| {
                                refs.iter()
                                    .filter_map(|x| x.path.segments.last().map(|s| s.ident.name))
                                    .collect()
                            })
                            .unwrap_or_default(),
                        def: r.id,
                        span: r.span,
                    });
                }
                Err((span, msg)) => skipped.push(Diag::new(
                    Some(span.unwrap_or(r.span)),
                    format!("rule `{}` skipped: {msg}", parsed.interner.get(r.name.name)),
                )),
            }
        }
    }
    (rules, info, skipped)
}

type Res2<T> = Result<T, (Option<Span>, String)>;

fn fail<T>(span: Span, msg: impl Into<String>) -> Res2<T> {
    Err((Some(span), msg.into()))
}

struct RuleLower<'a> {
    sig: &'a Arc<Signature>,
    pool: &'a mut TermPool,
    sorts: &'a FxMap<DefId, SortDeclId>,
    ops: &'a FxMap<DefId, OpDeclId>,
    b: RuleBuilder,
    svs: FxMap<DefId, SvId>,
    /// The generic slot of each `\sortVar` of the rule.
    sort_vars: FxMap<DefId, u32>,
    slots: u32,
    /// The sorts the binders around the current subterm bind, innermost last.
    binders: Vec<BoundSort>,
}

/// The sort a binder binds, as far as the rule states it.
#[derive(Clone, Copy, PartialEq, Eq)]
enum BoundSort {
    Sort(SortIdx),
    /// A `\sortVar` or a pattern's generic slot.
    Slot(u32),
    /// Inferred when the template is instantiated.
    Unknown,
}

/// A generic argument written in a rule: a sort, or a `\sortVar` (its slot).
enum GenArg {
    Sort(SortIdx),
    Var(u32),
}

/// What a term's head refers to.
enum Head<'ir> {
    Sv(SvId),
    /// An operator with its generic arguments, its meta arguments (the leading number literals)
    /// and its other arguments.
    Op(
        OpDeclId,
        &'ir [SortRef<'ir>],
        Vec<MetaValue>,
        &'ir [Term<'ir>],
    ),
    /// `var(n)` or `var<S>(n)`.
    Var(OpDeclId, &'ir [SortRef<'ir>], u64),
}

impl RuleLower<'_> {
    fn rule(&mut self, r: &ir::Rule<'static>) -> Res2<Rule> {
        // `\sortVar S \extends T;`: the slot of `S` is bound to `T` or a subsort of it
        for (i, sv) in r.sort_vars.iter().enumerate() {
            if let Some((_, e)) = sv.extends {
                let bound = self.sort_pat(e)?;
                self.b.slot_bound(i as u32, bound);
            }
        }
        for sv in r.schema_vars {
            let (mut kind, sort) = self.sv_sort(sv.sort)?;
            if let SchemaVarKind::Skolem { definitional } = sv.kind {
                if kind == SvKind::Formula || sort == SortReq::Any {
                    return fail(
                        sv.span,
                        "a Skolem constant needs a sort other than the formula and top sorts",
                    );
                }
                kind = SvKind::Skolem { definitional };
            }
            let id = self.b.declare_sv(sv.name.name, kind, sort);
            self.svs.insert(sv.id, id);
        }
        let mut find_sides = (false, false);
        let term_find = match r.find {
            None => {
                self.b.no_find();
                None
            }
            Some((_, TermOrSeq::Term(t))) => {
                let p = self.pat(t)?;
                self.b.find_term(p);
                Some(true)
            }
            Some((find_span, TermOrSeq::Seq(s))) => {
                if s.ante.len() > 1 || s.succ.len() > 1 {
                    return fail(
                        find_span,
                        "a sequent \\find has at most one formula per side",
                    );
                }
                let ante = s.ante.first().map(|t| self.pat(t)).transpose()?;
                let succ = s.succ.first().map(|t| self.pat(t)).transpose()?;
                find_sides = (ante.is_some(), succ.is_some());
                self.b.find_sequent(ante, succ);
                Some(false)
            }
        };
        if let Some((span, a)) = r.assumes {
            let TermOrSeq::Seq(s) = a else {
                return fail(span, "\\assumes needs a sequent");
            };
            for (side, ts) in [(Side::Antecedent, s.ante), (Side::Succedent, s.succ)] {
                for t in ts {
                    let p = self.pat(t)?;
                    self.b.assume(side, p);
                }
            }
        }
        for c in r.var_conds {
            match *c {
                ir::VarCond::NotFreeIn { span, sv, index } => {
                    let Head::Sv(sv) = self.head(sv)? else {
                        return fail(span, "\\notFreeIn needs a schema variable");
                    };
                    let Ok(index) = u32::try_from(index) else {
                        return fail(span, "binder index out of range");
                    };
                    self.b.cond(Cond::NoFreeVar { sv, index });
                }
                ir::VarCond::IsNumberLiteral { span, sv } => {
                    let Head::Sv(sv) = self.head(sv)? else {
                        return fail(span, "\\isNumberLiteral needs a schema variable");
                    };
                    self.b.cond(Cond::NumberLiteral { sv });
                }
            }
        }
        if let GoalSpecs::Specs(specs, _) = r.goal_specs {
            for g in specs {
                // As in KeY, the formulas of a sequent `\replacewith` on a side without a find
                // part are added to that side.
                let (mut extra_ante, mut extra_succ) = (Vec::new(), Vec::new());
                let replace = match g.replace_with {
                    None => Replace::Nothing,
                    Some(_) if term_find.is_none() => {
                        return fail(g.span, "a rule without \\find has no \\replacewith");
                    }
                    Some(TermOrSeq::Term(t)) if term_find == Some(true) => {
                        Replace::Term(self.tmpl(t)?)
                    }
                    Some(TermOrSeq::Seq(s)) if term_find == Some(false) => {
                        let mut ante = self.tmpls(s.ante)?;
                        let mut succ = self.tmpls(s.succ)?;
                        if !find_sides.0 {
                            extra_ante = std::mem::take(&mut ante);
                        }
                        if !find_sides.1 {
                            extra_succ = std::mem::take(&mut succ);
                        }
                        Replace::Sequent { ante, succ }
                    }
                    Some(_) => {
                        return fail(
                            g.span,
                            "\\replacewith must have the shape of \\find (a term or a sequent)",
                        );
                    }
                };
                let mut goal = GoalTemplate::new(replace);
                goal.label = g.name.map(|n| n.name);
                match g.add {
                    None => {}
                    Some(TermOrSeq::Seq(s)) => {
                        extra_ante.extend(self.tmpls(s.ante)?);
                        extra_succ.extend(self.tmpls(s.succ)?);
                    }
                    Some(TermOrSeq::Term(t)) => return fail(t.span, "\\add needs a sequent"),
                }
                goal.add_ante = extra_ante;
                goal.add_succ = extra_succ;
                self.b.goal(goal);
            }
        }
        let b = std::mem::replace(&mut self.b, RuleBuilder::new(self.sig.clone(), r.name.name));
        b.finish().map_err(|e| (Some(r.span), format!("{e:?}")))
    }

    fn sv_sort(&mut self, r: &SortRef<'static>) -> Res2<(SvKind, SortReq)> {
        if self.sort_var(r).is_none() && self.has_sort_var(r) {
            let p = self.sort_pat(r)?;
            return Ok((SvKind::Term, self.b.sort_pat(p)));
        }
        let s = match self.gen_arg(r)? {
            GenArg::Var(i) => return Ok((SvKind::Term, SortReq::Slot(i))),
            GenArg::Sort(s) => s,
        };
        Ok(if s == self.pool.formula() {
            (SvKind::Formula, SortReq::Any)
        } else if s == self.pool.top() {
            (SvKind::Term, SortReq::Any)
        } else {
            (SvKind::Term, SortReq::Sub(s))
        })
    }

    /// A sort or a `\sortVar` of the rule.
    fn gen_arg(&mut self, r: &SortRef<'static>) -> Res2<GenArg> {
        if let Some(i) = self.sort_var(r) {
            if !r.args.is_empty() {
                return fail(r.span, "a sort variable takes no generic arguments");
            }
            return Ok(GenArg::Var(i));
        }
        self.sort(r).map(GenArg::Sort)
    }

    /// Whether `r` mentions a `\sortVar` of the rule.
    fn has_sort_var(&self, r: &SortRef<'static>) -> bool {
        self.sort_var(r).is_some() || r.args.iter().any(|a| self.has_sort_var(a))
    }

    /// `r` as a sort pattern, its `\sortVar`s being their slots.
    fn sort_pat(&mut self, r: &SortRef<'static>) -> Res2<SortPat> {
        if let Some(i) = self.sort_var(r) {
            if !r.args.is_empty() {
                return fail(r.span, "a sort variable takes no generic arguments");
            }
            return Ok(SortPat::Param(i));
        }
        let Res::Def(_, def) = r.path.res else {
            return fail(r.span, "unresolved sort");
        };
        let Some(&decl) = self.sorts.get(&def) else {
            return fail(
                r.span,
                "not a sort of the signature (a generic parameter or meta sort)",
            );
        };
        let args = r
            .args
            .iter()
            .map(|a| self.sort_pat(a))
            .collect::<Res2<Vec<_>>>()?;
        Ok(SortPat::Inst { decl, args })
    }

    /// The slot of `r` if it is a `\sortVar` of the rule.
    fn sort_var(&self, r: &SortRef<'static>) -> Option<u32> {
        match r.path.res {
            Res::Def(_, def) => self.sort_vars.get(&def).copied(),
            _ => None,
        }
    }

    /// A ground sort.
    fn sort(&mut self, r: &SortRef<'static>) -> Res2<SortIdx> {
        let Res::Def(_, def) = r.path.res else {
            return fail(r.span, "unresolved sort");
        };
        if self.sort_vars.contains_key(&def) {
            return fail(
                r.span,
                "a sort variable can only be a schema variable's sort or a whole generic argument",
            );
        }
        let Some(&decl) = self.sorts.get(&def) else {
            return fail(
                r.span,
                "not a sort of the signature (a generic parameter or meta sort)",
            );
        };
        let mut args = Vec::with_capacity(r.args.len());
        for a in r.args {
            args.push(self.sort(a)?);
        }
        self.pool
            .mk_sort(decl, &args)
            .map_err(|e| (Some(r.span), e.to_string()))
    }

    fn head(&self, t: &Term<'static>) -> Res2<Head<'static>> {
        let (path, gens, subs) = match t.kind {
            TermKind::Path(p, g) => (p, g, &[][..]),
            TermKind::Call(p, g, s) => (p, g, s),
            TermKind::Num(_) => return fail(t.span, "number literals are not supported in rules"),
        };
        let Res::Def(kind, def) = path.res else {
            return fail(t.span, "unresolved name");
        };
        if kind == DefKind::SchemaVar {
            if !subs.is_empty() || !gens.is_empty() {
                return fail(t.span, "a schema variable takes no arguments");
            }
            return match self.svs.get(&def) {
                Some(&sv) => Ok(Head::Sv(sv)),
                None => fail(t.span, "schema variable of another rule"),
            };
        }
        let Some(&op) = self.ops.get(&def) else {
            return fail(t.span, "not an operator of the signature");
        };
        let d = self.sig.op_decl(op);
        if d.kind == OpKind::BoundVar {
            let [
                Term {
                    kind: TermKind::Num(n),
                    ..
                },
            ] = subs
            else {
                return fail(t.span, "a bound variable is `var(n)`, with a number `n`");
            };
            if gens.len() > 1 {
                return fail(t.span, "a bound variable has one sort argument");
            }
            return Ok(Head::Var(op, gens, *n));
        }
        // meta arguments are number literals, before the other arguments
        let n_meta = d.meta.len();
        if subs.len() < n_meta {
            return fail(t.span, "missing meta arguments");
        }
        let mut meta = Vec::with_capacity(n_meta);
        for (s, k) in subs[..n_meta].iter().zip(&d.meta) {
            match (&s.kind, k) {
                (TermKind::Num(n), MetaKind::Nat) => meta.push(MetaValue::Nat(*n)),
                _ => return fail(s.span, "a meta argument is a number literal"),
            }
        }
        if !gens.is_empty() && gens.len() != d.generics.len() {
            return fail(t.span, "wrong number of generic arguments");
        }
        Ok(Head::Op(op, gens, meta, &subs[n_meta..]))
    }

    /// The term, if it has no schema variables and no sort variables, and the sorts of its
    /// bound variables are known.
    fn ground(&mut self, t: &Term<'static>) -> Res2<Option<TermIdx>> {
        let (op, gens, meta, subs) = match self.head(t)? {
            Head::Sv(_) => return Ok(None),
            Head::Var(_, gens, n) => {
                let BoundSort::Sort(s) = self.var_sort(t.span, gens, n)? else {
                    return Ok(None);
                };
                let v = self.pool.mk_var(s, n);
                return v.map(Some).map_err(|e| (Some(t.span), e.to_string()));
            }
            Head::Op(op, gens, meta, subs) => (op, gens, meta, subs),
        };
        if gens.iter().any(|g| self.sort_var(g).is_some()) {
            return Ok(None);
        }
        let n_gens = self.sig.op_decl(op).generics.len();
        let infer = gens.is_empty() && n_gens > 0;
        let mut ga = Vec::with_capacity(gens.len());
        for g in gens {
            ga.push(self.sort(g)?);
        }
        let bound: Vec<BoundSort> = if infer {
            vec![BoundSort::Unknown; n_gens]
        } else {
            ga.iter().map(|&s| BoundSort::Sort(s)).collect()
        };
        let mut args = Vec::with_capacity(subs.len());
        for (i, s) in subs.iter().enumerate() {
            let x = self.under_binder(op, &bound, i, |l| l.ground(s))?;
            match x {
                Some(x) => args.push(x),
                None => return Ok(None),
            }
        }
        let r = if infer {
            self.pool.mk_inferred(op, &meta, &args)
        } else {
            self.pool
                .mk_op(op, &ga, &meta)
                .and_then(|o| self.pool.mk(o, &args))
        };
        r.map(Some).map_err(|e| (Some(t.span), e.to_string()))
    }

    /// Runs `f` for the argument `i` of `op`, with the variable `op` binds there (if any) on the
    /// binder stack. `gens` are the generic arguments of `op`.
    fn under_binder<T>(
        &mut self,
        op: OpDeclId,
        gens: &[BoundSort],
        i: usize,
        f: impl FnOnce(&mut Self) -> Res2<T>,
    ) -> Res2<T> {
        let bound = match &self.sig.op_decl(op).bind {
            Some(b) if binds_arg(b.mask(), i) => Some(b.var_sort.clone()),
            _ => None,
        };
        let Some(var_sort) = bound else {
            return f(self);
        };
        let s = self.bound_sort(&var_sort, gens);
        self.binders.push(s);
        let r = f(self);
        self.binders.pop();
        r
    }

    /// The sort `p` of a binder's declaration with its generic arguments `gens`.
    fn bound_sort(&mut self, p: &SortPat, gens: &[BoundSort]) -> BoundSort {
        match p {
            SortPat::Param(i) => gens.get(*i as usize).copied().unwrap_or(BoundSort::Unknown),
            SortPat::Inst { decl, args } => {
                let mut a = Vec::with_capacity(args.len());
                for x in args {
                    match self.bound_sort(x, gens) {
                        BoundSort::Sort(s) => a.push(s),
                        _ => return BoundSort::Unknown,
                    }
                }
                self.pool
                    .mk_sort(*decl, &a)
                    .map_or(BoundSort::Unknown, BoundSort::Sort)
            }
        }
    }

    /// The sort of `var(n)` (`var<S>(n)` if `gens` has `S`) here.
    fn var_sort(&mut self, span: Span, gens: &[SortRef<'static>], n: u64) -> Res2<BoundSort> {
        let Some(i) = (self.binders.len() as u64)
            .checked_sub(n + 1)
            .map(|i| i as usize)
        else {
            return fail(span, format!("`var({n})` is not bound here"));
        };
        let bound = self.binders[i];
        let Some(g) = gens.first() else {
            return Ok(bound);
        };
        let stated = match self.gen_arg(g)? {
            GenArg::Sort(s) => BoundSort::Sort(s),
            GenArg::Var(i) => BoundSort::Slot(i),
        };
        if bound != BoundSort::Unknown && bound != stated {
            return fail(
                span,
                format!("`var({n})` has another sort than its binder binds"),
            );
        }
        Ok(stated)
    }

    fn pat(&mut self, t: &Term<'static>) -> Res2<PatId> {
        if let Some(g) = self.ground(t)? {
            return Ok(self.b.ground(g));
        }
        let err = |e| (Some(t.span), format!("{e:?}"));
        match self.head(t)? {
            Head::Sv(sv) => self.b.sv(sv).map_err(err),
            Head::Var(op, gens, n) => {
                let g = match self.var_sort(t.span, gens, n)? {
                    BoundSort::Sort(s) => GenPat::Exact(s),
                    BoundSort::Slot(i) => GenPat::Slot(i),
                    BoundSort::Unknown => {
                        self.slots += 1;
                        GenPat::Slot(self.slots - 1)
                    }
                };
                let meta = [MetaPat::Exact(MetaValue::Nat(n))];
                self.b.app(op, &[g], &meta, &[]).map_err(err)
            }
            Head::Op(op, gens, meta, subs) => {
                let n_gens = self.sig.op_decl(op).generics.len();
                let gp: Vec<GenPat> = if gens.is_empty() {
                    (0..n_gens)
                        .map(|_| {
                            self.slots += 1;
                            GenPat::Slot(self.slots - 1)
                        })
                        .collect()
                } else {
                    gens.iter()
                        .map(|g| {
                            self.gen_arg(g).map(|a| match a {
                                GenArg::Sort(s) => GenPat::Exact(s),
                                GenArg::Var(i) => GenPat::Slot(i),
                            })
                        })
                        .collect::<Res2<_>>()?
                };
                let bound: Vec<BoundSort> = gp
                    .iter()
                    .map(|g| match g {
                        GenPat::Exact(s) => BoundSort::Sort(*s),
                        GenPat::Slot(i) => BoundSort::Slot(*i),
                    })
                    .collect();
                let mut args = Vec::with_capacity(subs.len());
                for (i, s) in subs.iter().enumerate() {
                    args.push(self.under_binder(op, &bound, i, |l| l.pat(s))?);
                }
                let meta: Vec<MetaPat> = meta.into_iter().map(MetaPat::Exact).collect();
                self.b.app(op, &gp, &meta, &args).map_err(err)
            }
        }
    }

    fn tmpl(&mut self, t: &Term<'static>) -> Res2<TmplId> {
        if let Some(g) = self.ground(t)? {
            // templates evaluate substitutions (patterns keep them literal)
            let g = self
                .pool
                .eval_substs(g)
                .map_err(|e| (Some(t.span), e.to_string()))?;
            return Ok(self.b.tmpl_ground(g));
        }
        let err = |e| (Some(t.span), format!("{e:?}"));
        match self.head(t)? {
            Head::Sv(sv) => self.b.tmpl_sv(sv).map_err(err),
            Head::Var(op, gens, n) => {
                let g = match self.var_sort(t.span, gens, n)? {
                    BoundSort::Sort(s) => GenTmpl::Exact(s),
                    BoundSort::Slot(i) => GenTmpl::Slot(i),
                    BoundSort::Unknown => {
                        return fail(
                            t.span,
                            format!(
                                "the sort of `var({n})` is not known: write `var<S>({n})` or \
                                 give its binder generic arguments"
                            ),
                        );
                    }
                };
                self.b
                    .tmpl_app(op, &[g], &[MetaValue::Nat(n)], &[])
                    .map_err(err)
            }
            Head::Op(op, gens, meta, subs) => {
                let n_gens = self.sig.op_decl(op).generics.len();
                let gt: Vec<GenTmpl> = if gens.is_empty() {
                    vec![GenTmpl::Infer; n_gens]
                } else {
                    gens.iter()
                        .map(|g| {
                            self.gen_arg(g).map(|a| match a {
                                GenArg::Sort(s) => GenTmpl::Exact(s),
                                GenArg::Var(i) => GenTmpl::Slot(i),
                            })
                        })
                        .collect::<Res2<_>>()?
                };
                let bound: Vec<BoundSort> = gt
                    .iter()
                    .map(|g| match g {
                        GenTmpl::Exact(s) => BoundSort::Sort(*s),
                        GenTmpl::Slot(i) => BoundSort::Slot(*i),
                        GenTmpl::Infer => BoundSort::Unknown,
                    })
                    .collect();
                let mut args = Vec::with_capacity(subs.len());
                for (i, s) in subs.iter().enumerate() {
                    args.push(self.under_binder(op, &bound, i, |l| l.tmpl(s))?);
                }
                self.b.tmpl_app(op, &gt, &meta, &args).map_err(err)
            }
        }
    }

    fn tmpls(&mut self, ts: &[Term<'static>]) -> Res2<Vec<TmplId>> {
        ts.iter().map(|t| self.tmpl(t)).collect()
    }
}
