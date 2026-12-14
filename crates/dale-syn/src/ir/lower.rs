use dale_util::hash::FxMap;

use dale_util::arena::DroplessArena;
use smallvec::SmallVec;

use super::*;
use crate::{
    cost::Stage,
    ctx::Ctx,
    raw_theory::{self as raw, NodeId},
    resolve::Resolver,
};

pub fn lower<'ir>(file: raw::File, cx: Ctx<'ir>, resolver: Resolver) -> (Map<'ir>, Vec<Span>) {
    let mut lcx = LowerCtx::new(cx, resolver);
    let file = lcx.lower_file(file);
    (
        Map {
            file,
            items: lcx.items,
            defs: lcx.defs,
            sorts: FxMap::default(),
        },
        lcx.errors,
    )
}

struct LowerCtx<'ir> {
    cx: Ctx<'ir>,
    resolver: Resolver,
    arena: &'ir DroplessArena,
    current_ir_id: IrId,
    node_id_to_ir_id: FxMap<NodeId, IrId>,
    items: FxMap<ItemId, &'ir Item<'ir>>,
    defs: FxMap<DefId, Def<'ir>>,
    errors: Vec<Span>,
}

impl<'ir> LowerCtx<'ir> {
    fn new(cx: Ctx<'ir>, resolver: Resolver) -> Self {
        Self {
            cx,
            resolver,
            arena: cx.ir_arena,
            current_ir_id: IrId::ZERO,
            node_id_to_ir_id: FxMap::default(),
            items: FxMap::default(),
            defs: FxMap::default(),
            errors: Default::default(),
        }
    }
}

impl<'ir> LowerCtx<'ir> {
    fn ir_id(&self, id: NodeId) -> IrId {
        *self.node_id_to_ir_id.get(&id).expect("Ir id")
    }

    fn lower_span(&self, span: &raw::Span) -> Span {
        self.cx.files.span(*span)
    }

    fn lower_ident(&self, ident: &raw::Ident) -> Ident {
        Ident {
            span: self.lower_span(&ident.span),
            name: ident.node,
        }
    }

    fn lower_node_id(&mut self, node_id: raw::NodeId) -> IrId {
        let id = self.current_ir_id;
        self.current_ir_id.increment_by(1);
        let old = self.node_id_to_ir_id.insert(node_id, id);
        assert!(old.is_none(), "Already created IR id for {:?}", node_id);
        id
    }

    fn lower_file(&mut self, file: raw::File) -> File<'ir> {
        let items = self.lower_module_items(&file.items);
        File {
            id: FileId::ZERO,
            items,
        }
    }

    fn lower_module_items(&mut self, items: &[raw::ModuleItem]) -> &'ir [ModuleItem<'ir>] {
        self.arena.alloc_from_iter(items.iter().map(|i| match i {
            raw::ModuleItem::Theory(t) => ModuleItem::Theory(self.lower_theory(t)),
            raw::ModuleItem::Module(m) => ModuleItem::Module(self.lower_module(m)),
        }))
    }

    fn lower_module(&mut self, module: &raw::Module) -> Module<'ir> {
        Module {
            id: self.resolver.def_id(module.id),
            name: self.lower_ident(&module.name),
            span: self.lower_span(&module.span),
            external: module.external,
            items: self.lower_module_items(&module.items),
        }
    }

    fn lower_theory(&mut self, theory: &raw::Theory) -> Theory<'ir> {
        let id = self.resolver.def_id(theory.id);
        let name = self.lower_ident(&theory.name);
        let items = self
            .arena
            .alloc_from_iter(theory.items.iter().flat_map(|x| self.lower_item_refs(x)));
        for i in &theory.items {
            self.lower_item(i);
        }
        Theory {
            id,
            name,
            items,
            problem: theory.problem,
        }
    }

    /// The ids of the IR items of a raw item: one, except for a nested `\\use` (`\\use T::{a, b};`),
    /// which becomes one item per leaf (`\\use T::a; \\use T::b;`).
    fn lower_item_refs(&mut self, item: &raw::Item) -> SmallVec<[ItemId; 1]> {
        let mut ids = SmallVec::new();
        match &item.kind {
            raw::ItemKind::Use(
                tree @ raw::UseTree {
                    kind: raw::UseTreeKind::Nested { .. },
                    ..
                },
            ) => self.lower_item_id_use_tree(tree, &mut ids),
            _ => ids.push(ItemId {
                id: self.lower_node_id(item.id),
            }),
        }
        ids
    }

    /// The ids of the leaves of a nested use tree.
    fn lower_item_id_use_tree(&mut self, tree: &raw::UseTree, vec: &mut SmallVec<[ItemId; 1]>) {
        let raw::UseTreeKind::Nested { items, .. } = &tree.kind else {
            return;
        };
        for &(ref nested, id) in items {
            if let raw::UseTreeKind::Nested { .. } = nested.kind {
                self.lower_item_id_use_tree(nested, vec);
            } else {
                vec.push(ItemId {
                    id: self.lower_node_id(id),
                });
            }
        }
    }

    fn lower_item(&mut self, item: &raw::Item) {
        if let raw::ItemKind::Use(tree) = &item.kind
            && let raw::UseTreeKind::Nested { .. } = tree.kind
        {
            let prefix = raw::Path {
                segments: Vec::new(),
                span: tree.span,
            };
            self.lower_nested_use(tree, &prefix);
            return;
        }
        let span = self.lower_span(&item.span);
        let kind = self.lower_item_kind(&item.kind, item.id);
        self.add_item(item.id, span, kind);
    }

    fn add_item(&mut self, raw_id: NodeId, span: Span, kind: ItemKind<'ir>) {
        let id = ItemId {
            id: self.ir_id(raw_id),
        };
        let i = self.arena.alloc(Item { id, span, kind });
        let old = self.items.insert(id, i);
        assert!(old.is_none(), "Already have item for {id:?}");
    }

    /// Lowers the leaves of the nested use tree `tree` (below `prefix`), each to an item of its
    /// own.
    fn lower_nested_use(&mut self, tree: &raw::UseTree, prefix: &raw::Path) {
        let raw::UseTreeKind::Nested { items, .. } = &tree.kind else {
            unreachable!("not a nested use tree")
        };
        let prefix = raw::Path {
            segments: prefix
                .segments
                .iter()
                .chain(tree.prefix.segments.iter())
                .cloned()
                .collect(),
            span: prefix.span,
        };
        for (t, id) in items {
            if let raw::UseTreeKind::Nested { .. } = t.kind {
                self.lower_nested_use(t, &prefix);
            } else {
                let span = self.lower_span(&t.span);
                let kind = self.lower_use_tree(t, &prefix, *id);
                self.add_item(*id, span, kind);
            }
        }
    }

    fn lower_item_kind(&mut self, kind: &raw::ItemKind, id: NodeId) -> ItemKind<'ir> {
        match kind {
            raw::ItemKind::Use(use_tree) => {
                let prefix = raw::Path {
                    segments: Vec::new(),
                    span: use_tree.span,
                };
                self.lower_use_tree(use_tree, &prefix, id)
            }
            raw::ItemKind::Operators(ops) => ItemKind::Operators(
                self.arena
                    .alloc_from_iter(ops.iter().map(|f| self.lower_operator_decl(f))),
            ),
            raw::ItemKind::Sorts(sort_decls) => ItemKind::Sorts(
                self.arena
                    .alloc_from_iter(sort_decls.iter().map(|s| self.lower_sort_decl(s))),
            ),
            raw::ItemKind::DataTypes(_data_type_decls) => todo!(),
            raw::ItemKind::Functions(fns) => ItemKind::Functions(
                self.arena
                    .alloc_from_iter(fns.iter().map(|f| self.lower_function_decl(f))),
            ),
            raw::ItemKind::Predicates(preds) => ItemKind::Predicates(
                self.arena
                    .alloc_from_iter(preds.iter().map(|p| self.lower_pred_decl(p))),
            ),
            raw::ItemKind::Axioms() => todo!(),
            raw::ItemKind::Rules(rules) => ItemKind::Rules(
                self.arena
                    .alloc_from_iter(rules.iter().map(|r| self.lower_rule(r))),
            ),
            raw::ItemKind::RuleSets(rule_sets) => ItemKind::RuleSets(
                self.arena
                    .alloc_from_iter(rule_sets.iter().map(|r| self.lower_rule_set_decl(r))),
            ),
            raw::ItemKind::Costs(items) => ItemKind::Costs(
                self.arena
                    .alloc_from_iter(items.iter().map(|c| self.lower_cost_item(c))),
            ),
            raw::ItemKind::TermOrder(decls) => ItemKind::TermOrder(
                self.arena
                    .alloc_from_iter(decls.iter().map(|d| self.lower_term_order_decl(d))),
            ),
            raw::ItemKind::Triggers(decls) => ItemKind::Triggers(
                self.arena
                    .alloc_from_iter(decls.iter().map(|d| self.lower_trigger_decl(d))),
            ),
            raw::ItemKind::Options(decls) => {
                let decls: Vec<OptionDecl<'ir>> =
                    decls.iter().map(|d| self.lower_option_decl(d)).collect();
                ItemKind::Options(self.arena.alloc_from_iter(decls))
            }
            raw::ItemKind::Settings(ss) => {
                let ss: Vec<Setting<'ir>> = ss
                    .iter()
                    .map(|x| {
                        let last = x.option.segments.last().expect("non-empty path").id;
                        Setting {
                            span: self.lower_span(&x.span),
                            option: self.lower_path(&x.option, last),
                            value: self.lower_ident(&x.value),
                            value_res: self.resolver.get_res(x.id).unwrap_or(Res::Err),
                        }
                    })
                    .collect();
                ItemKind::Settings(self.arena.alloc_from_iter(ss))
            }
            raw::ItemKind::Problem(seq) => ItemKind::Problem(self.arena.alloc(self.lower_seq(seq))),
        }
    }

    fn lower_use_tree(
        &mut self,
        tree: &raw::UseTree,
        prefix: &raw::Path,
        id: NodeId,
    ) -> ItemKind<'ir> {
        let path = &tree.prefix;
        let segments = prefix
            .segments
            .iter()
            .chain(path.segments.iter())
            .cloned()
            .collect();

        match tree.kind {
            raw::UseTreeKind::Simple(_) => {
                let ident = tree.ident();

                // First, apply the prefix to the path.
                let path = raw::Path {
                    segments,
                    span: path.span,
                };

                let res = self.lower_import_res(id);
                let path = self.lower_use_path(res, &path);
                let ident = self.lower_ident(&ident);
                ItemKind::Use(path, UseKind::Single(ident))
            }
            raw::UseTreeKind::Nested { .. } => {
                unreachable!("nested use trees are lowered leaf by leaf")
            }
            raw::UseTreeKind::Glob => {
                let res = self
                    .resolver
                    .get_res(segments.last().unwrap().id)
                    .expect("Res");
                let res = match res {
                    Res::Def(DefKind::Theory | DefKind::File, _) => PerNS {
                        op_ns: None,
                        theory_ns: Some(res),
                        rule_ns: None,
                        rule_set_ns: None,
                        sort_ns: None,
                        cost_ns: None,
                    },
                    Res::Def(DefKind::Operator | DefKind::Pred | DefKind::Fn, _) => PerNS {
                        op_ns: Some(res),
                        theory_ns: None,
                        rule_ns: None,
                        rule_set_ns: None,
                        sort_ns: None,
                        cost_ns: None,
                    },
                    Res::Def(DefKind::Sort | DefKind::DataType, _) => PerNS {
                        op_ns: None,
                        theory_ns: None,
                        rule_ns: None,
                        rule_set_ns: None,
                        sort_ns: Some(res),
                        cost_ns: None,
                    },
                    Res::Def(DefKind::Rule, _) => PerNS {
                        op_ns: None,
                        theory_ns: None,
                        rule_ns: Some(res),
                        rule_set_ns: None,
                        sort_ns: None,
                        cost_ns: None,
                    },
                    Res::Def(DefKind::RuleSet, _) => PerNS {
                        op_ns: None,
                        theory_ns: None,
                        rule_ns: None,
                        rule_set_ns: Some(res),
                        sort_ns: None,
                        cost_ns: None,
                    },
                    Res::Def(DefKind::CostConst | DefKind::CostFn, _) => PerNS {
                        op_ns: None,
                        theory_ns: None,
                        rule_ns: None,
                        rule_set_ns: None,
                        sort_ns: None,
                        cost_ns: Some(res),
                    },
                    Res::Err => {
                        let err = Some(Res::Err);
                        PerNS {
                            op_ns: err,
                            theory_ns: err,
                            rule_ns: err,
                            rule_set_ns: err,
                            sort_ns: err,
                            cost_ns: err,
                        }
                    }
                    _ => panic!("Invalid use"),
                };
                let path = raw::Path {
                    segments,
                    span: path.span,
                };
                let path = self.lower_use_path(res, &path);
                ItemKind::Use(path, UseKind::Glob)
            }
        }
    }

    fn lower_import_res(&self, id: NodeId) -> PerNS<Option<Res>> {
        let per_ns = self.resolver.get_import_res(id);
        if per_ns.is_empty() {
            // Propagate the error to all namespaces, just to be sure.
            let err = Some(Res::Err);
            return PerNS {
                op_ns: err,
                theory_ns: err,
                rule_ns: err,
                rule_set_ns: err,
                sort_ns: err,
                cost_ns: err,
            };
        }
        per_ns
    }

    fn lower_use_path(&mut self, res: PerNS<Option<Res>>, path: &raw::Path) -> &'ir UsePath<'ir> {
        assert!(!res.is_empty());
        self.arena.alloc(UsePath {
            res,
            segments: self.arena.alloc_from_iter(path.segments.iter().map(|seg| {
                // The segments of the prefix of a nested use tree are shared by its leaves,
                // and so are their ids.
                match self.node_id_to_ir_id.get(&seg.id) {
                    Some(&id) => PathSegment {
                        id,
                        ident: self.lower_ident(&seg.ident),
                        span: self.lower_span(&seg.span),
                    },
                    None => self.lower_path_segment(seg),
                }
            })),
            span: self.lower_span(&path.span),
        })
    }

    fn lower_operator_decl(&mut self, o: &raw::FunctionDecl) -> OperatorDecl<'ir> {
        let id = self.resolver.def_id(o.id);
        let name = self.lower_ident(&o.name);
        let params = self
            .arena
            .alloc_from_iter(o.params.iter().map(|p| self.lower_generic_param(p)));
        let bind = o.bind.as_ref().map(|b| self.lower_bind_spec(b));
        let arg_sort_refs = self
            .arena
            .alloc_from_iter(o.arg_sorts.iter().map(|s| self.lower_sort_ref(s)));
        let sort_ref = self.arena.alloc(self.lower_sort_ref(&o.sort));
        let od = OperatorDecl {
            id,
            rigid: o.modifiers.rigid,
            name,
            params,
            bind,
            arg_sort_refs,
            sort_ref,
        };
        self.defs.insert(id, Def::OpDecl(od));
        od
    }

    fn lower_function_decl(&mut self, o: &raw::FunctionDecl) -> FunctionDecl<'ir> {
        let id = self.resolver.def_id(o.id);
        let name = self.lower_ident(&o.name);
        let params = self
            .arena
            .alloc_from_iter(o.params.iter().map(|p| self.lower_generic_param(p)));
        let bind = o.bind.as_ref().map(|b| self.lower_bind_spec(b));
        let arg_sort_refs = self
            .arena
            .alloc_from_iter(o.arg_sorts.iter().map(|s| self.lower_sort_ref(s)));
        let sort_ref = self.arena.alloc(self.lower_sort_ref(&o.sort));
        let fd = FunctionDecl {
            id,
            modifiers: self.lower_fn_modifiers(o.modifiers),
            name,
            params,
            bind,
            arg_sort_refs,
            sort_ref,
        };
        self.defs.insert(id, Def::FnDecl(fd));
        fd
    }

    fn lower_pred_decl(&mut self, o: &raw::PredicateDecl) -> PredicateDecl<'ir> {
        let id = self.resolver.def_id(o.id);
        let name = self.lower_ident(&o.name);
        let params = self
            .arena
            .alloc_from_iter(o.params.iter().map(|p| self.lower_generic_param(p)));
        let bind = o.bind.as_ref().map(|b| self.lower_bind_spec(b));
        let arg_sort_refs = self
            .arena
            .alloc_from_iter(o.arg_sorts.iter().map(|s| self.lower_sort_ref(s)));
        let pd = PredicateDecl {
            id,
            rigid: o.rigid,
            eval: o.eval.as_ref().map(|i| self.lower_ident(i)),
            name,
            params,
            bind,
            arg_sort_refs,
        };
        self.defs.insert(id, Def::PredDecl(pd));
        pd
    }

    fn lower_sort_decl(&mut self, s: &raw::SortDecl) -> SortDecl<'ir> {
        let id = self.resolver.def_id(s.id);
        let modifiers = self.lower_sort_modifiers(s.modifiers);
        let span = self.lower_span(&s.span);
        let name = self.lower_ident(&s.name);
        let params = self
            .arena
            .alloc_from_iter(s.params.iter().map(|p| self.lower_generic_param(p)));
        let extends: Option<(Span, &SortRef<'ir>)> = s.extends.as_ref().map(|(sp, e)| {
            (
                self.lower_span(sp),
                &*self.arena.alloc(self.lower_sort_ref(e)),
            )
        });
        let sd = SortDecl {
            id,
            modifiers,
            span,
            name,
            params,
            extends,
        };
        self.defs.insert(id, Def::SortDecl(sd));
        sd
    }

    fn lower_rule(&mut self, r: &raw::Rule) -> Rule<'ir> {
        let id = self.resolver.def_id(r.id);
        let name = self.lower_ident(&r.name);
        let sort_vars: Vec<SortVarDecl<'ir>> = r
            .sort_vars
            .iter()
            .map(|p| SortVarDecl {
                param: self.lower_generic_param(&p.param),
                extends: p.extends.as_ref().map(|(sp, e)| {
                    (
                        self.lower_span(sp),
                        &*self.arena.alloc(self.lower_sort_ref(e)),
                    )
                }),
            })
            .collect();
        let sort_vars = self.arena.alloc_from_iter(sort_vars);
        let schema_vars = self
            .arena
            .alloc_from_iter(r.schema_vars.iter().map(|sv| self.lower_schema_var(sv)));
        let assumes = r
            .assumes
            .as_ref()
            .map(|s| (self.lower_span(&s.span), self.lower_term_or_seq(&s.node)));
        let find = r
            .find
            .as_ref()
            .map(|s| (self.lower_span(&s.span), self.lower_term_or_seq(&s.node)));
        let var_conds = self
            .arena
            .alloc_from_iter(r.var_conds.iter().map(|c| match c {
                raw::VarCond::NotFreeIn { span, sv, index } => VarCond::NotFreeIn {
                    span: self.lower_span(span),
                    sv: self.arena.alloc(self.lower_term(sv)),
                    index: *index,
                },
                raw::VarCond::IsNumberLiteral { span, sv } => VarCond::IsNumberLiteral {
                    span: self.lower_span(span),
                    sv: self.arena.alloc(self.lower_term(sv)),
                },
            }));
        let goal_specs = self.lower_goal_specs(&r.goal_specs);
        let rule_sets: Option<(Span, &[RuleSetRef<'_>])> = r.rule_sets.as_ref().map(|rs| {
            (
                self.lower_span(&rs.span),
                self.arena
                    .alloc_from_iter(rs.node.iter().map(|r| self.lower_rule_set_ref(r)))
                    as &[RuleSetRef],
            )
        });
        let display_name = r.display_name.as_ref().map(|i| self.lower_ident(i));
        let span = self.lower_span(&r.span);
        Rule {
            id,
            name,
            sort_vars,
            schema_vars,
            assumes,
            find,
            var_conds,
            goal_specs,
            rule_sets,
            display_name,
            span,
        }
    }

    fn lower_fn_modifiers(&mut self, m: raw::FunctionModifiers) -> FunctionModifiers {
        FunctionModifiers {
            rigid: m.rigid,
            unique: m.unique,
            skolem: m.skolem,
            bound_var: m.bound_var,
            subst: m.subst,
            swap_bound: m.swap_bound,
            eval: m.eval.as_ref().map(|i| self.lower_ident(i)),
        }
    }

    fn lower_bind_spec(&mut self, b: &raw::BindSpec) -> BindSpec<'ir> {
        BindSpec {
            sort: self.arena.alloc(self.lower_sort_ref(&b.sort)),
            args: self.arena.alloc_from_iter(b.args.iter().copied()),
            span: self.lower_span(&b.span),
        }
    }

    fn lower_sort_modifiers(&mut self, m: raw::SortModifiers) -> SortModifiers {
        SortModifiers {
            formula: m.formula,
            meta: m.meta,
            top: m.top,
        }
    }

    fn lower_generic_param(&mut self, p: &raw::GenericParam) -> GenericParam {
        let id = self.resolver.def_id(p.id);
        let name = self.lower_ident(&p.name);
        let gp = GenericParam { id, name };
        self.defs.insert(id, Def::GenParam(gp));
        gp
    }

    fn lower_sort_ref(&mut self, s: &raw::Sort) -> SortRef<'ir> {
        let id = self.lower_node_id(s.id);
        let span = self.lower_span(&s.span);
        let (name, args): (&Path<'_>, &[SortRef<'_>]) = match &s.kind {
            raw::SortKind::Simple(path) => (self.arena.alloc(self.lower_path(path, s.id)), &[]),
            raw::SortKind::Parametric(path, generic_args) => (
                self.arena.alloc(self.lower_path(path, s.id)),
                self.lower_sort_refs(generic_args),
            ),
        };
        SortRef {
            id,
            span,
            path: name,
            args,
        }
    }

    fn lower_sort_refs(&mut self, sorts: &[raw::Sort]) -> &'ir [SortRef<'ir>] {
        self.arena
            .alloc_from_iter(sorts.iter().map(|s| self.lower_sort_ref(s)))
    }

    fn lower_path(&mut self, path: &raw::Path, id: NodeId) -> Path<'ir> {
        let span = self.lower_span(&path.span);
        let res = self.resolver.get_res(id).unwrap_or_else(|| {
            self.errors.push(span);
            Res::Err
        });
        let segments = self
            .arena
            .alloc_from_iter(path.segments.iter().map(|s| self.lower_path_segment(s)));
        Path {
            span,
            segments,
            res,
        }
    }

    fn lower_path_segment(&mut self, s: &raw::PathSegment) -> PathSegment {
        let id = self.lower_node_id(s.id);
        let ident = self.lower_ident(&s.ident);
        let span = self.lower_span(&s.span);
        PathSegment { id, ident, span }
    }

    fn lower_goal_specs(&mut self, s: &raw::GoalSpecs) -> GoalSpecs<'ir> {
        match s {
            raw::GoalSpecs::CloseGoal(node_id, span) => {
                GoalSpecs::CloseGoal(self.lower_node_id(*node_id), self.lower_span(span))
            }
            raw::GoalSpecs::Specs(goal_specs, span) => GoalSpecs::Specs(
                self.arena
                    .alloc_from_iter(goal_specs.iter().map(|s| self.lower_goal_spec(s))),
                self.lower_span(span),
            ),
        }
    }

    fn lower_goal_spec(&mut self, s: &raw::GoalSpec) -> GoalSpec<'ir> {
        let span = self.lower_span(&s.span);
        let id = self.lower_node_id(s.id);
        let name = s.name.as_ref().map(|i| self.lower_ident(i));
        let replace_with = s.replace_with.as_ref().map(|r| self.lower_term_or_seq(r));
        let add = s.add.as_ref().map(|a| self.lower_term_or_seq(a));
        GoalSpec {
            id,
            name,
            replace_with,
            add,
            span,
        }
    }

    fn lower_term_or_seq(&mut self, ts: &raw::TermOrSeq) -> TermOrSeq<'ir> {
        match ts {
            raw::TermOrSeq::Term(term) => TermOrSeq::Term(self.arena.alloc(self.lower_term(term))),
            raw::TermOrSeq::Seq(seq) => TermOrSeq::Seq(self.arena.alloc(self.lower_seq(seq))),
        }
    }

    fn lower_seq(&mut self, s: &raw::Seq) -> Seq<'ir> {
        let id = self.lower_node_id(s.id);
        let ante = self
            .arena
            .alloc_from_iter(s.ante.iter().map(|t| self.lower_term(t)));
        let succ = self
            .arena
            .alloc_from_iter(s.succ.iter().map(|t| self.lower_term(t)));
        Seq { id, ante, succ }
    }

    fn lower_term(&mut self, t: &raw::Term) -> Term<'ir> {
        let id = self.lower_node_id(t.id);
        let span = self.lower_span(&t.span);
        let kind = match &t.kind {
            raw::TermKind::Path(path) => {
                TermKind::Path(self.arena.alloc(self.lower_path(path, t.id)), &[])
            }
            raw::TermKind::ParametricPath(path, generic_args) => TermKind::Path(
                self.arena.alloc(self.lower_path(path, t.id)),
                self.lower_sort_refs(generic_args),
            ),
            raw::TermKind::Call(path, terms) => TermKind::Call(
                self.arena.alloc(self.lower_path(path, t.id)),
                &[],
                self.arena
                    .alloc_from_iter(terms.iter().map(|t| self.lower_term(t))),
            ),
            raw::TermKind::ParametricCall(path, generic_args, terms) => TermKind::Call(
                self.arena.alloc(self.lower_path(path, t.id)),
                self.lower_sort_refs(generic_args),
                self.arena
                    .alloc_from_iter(terms.iter().map(|t| self.lower_term(t))),
            ),
            raw::TermKind::Num(n) => TermKind::Num(*n),
        };
        Term { id, span, kind }
    }

    fn lower_schema_var(&mut self, sv: &raw::SchemaVarDecl) -> SchemaVarDecl<'ir> {
        let id = self.resolver.def_id(sv.id);
        let span = self.lower_span(&sv.span);
        let name = self.lower_ident(&sv.name);
        let sort = self.arena.alloc(self.lower_sort_ref(&sv.sort));
        let sv = SchemaVarDecl {
            id,
            span,
            kind: sv.kind,
            name,
            sort,
        };
        self.defs.insert(id, Def::SchemaVar(sv));
        sv
    }

    fn lower_rule_set_ref(&mut self, r: &raw::RuleSetRef) -> RuleSetRef<'ir> {
        let id = self.lower_node_id(r.id);
        let path = self.lower_path(&r.path, r.id);
        let args = self
            .arena
            .alloc_from_iter(r.args.iter().map(|a| self.lower_expr(a)));
        RuleSetRef { id, path, args }
    }

    fn lower_term_order_decl(&mut self, d: &raw::TermOrderDecl) -> TermOrderDecl<'ir> {
        let span = self.lower_span(&d.span);
        let mut groups = Vec::with_capacity(d.groups.len());
        for g in &d.groups {
            let paths: Vec<Path<'ir>> = g
                .iter()
                .map(|p| {
                    let last = p.segments.last().expect("non-empty path").id;
                    self.lower_path(p, last)
                })
                .collect();
            groups.push(&*self.arena.alloc_from_iter(paths));
        }
        TermOrderDecl {
            span,
            kind: d.kind,
            groups: self.arena.alloc_from_iter(groups),
        }
    }

    fn lower_option_decl(&mut self, d: &raw::OptionDecl) -> OptionDecl<'ir> {
        let id = self.resolver.def_id(d.id);
        let values: Vec<OptionValue> = d
            .values
            .iter()
            .map(|v| {
                let value = OptionValue {
                    id: self.resolver.def_id(v.id),
                    span: self.lower_span(&v.span),
                    name: self.lower_ident(&v.name),
                    default: v.default,
                    option: id,
                };
                self.defs.insert(value.id, Def::OptionValue(value));
                value
            })
            .collect();
        let decl = OptionDecl {
            id,
            span: self.lower_span(&d.span),
            name: self.lower_ident(&d.name),
            values: self.arena.alloc_from_iter(values),
        };
        self.defs.insert(id, Def::Option(decl));
        decl
    }

    fn lower_trigger_decl(&mut self, d: &raw::TriggerDecl) -> TriggerDecl<'ir> {
        let span = self.lower_span(&d.span);
        let ops: Vec<TriggerOp<'ir>> = d
            .ops
            .iter()
            .map(|o| {
                let last = o.path.segments.last().expect("non-empty path").id;
                TriggerOp {
                    span: self.lower_span(&o.span),
                    path: self.lower_path(&o.path, last),
                    args: o
                        .args
                        .as_ref()
                        .map(|a| &*self.arena.alloc_from_iter(a.iter().copied())),
                }
            })
            .collect();
        TriggerDecl {
            span,
            kind: d.kind,
            ops: self.arena.alloc_from_iter(ops),
        }
    }

    fn lower_rule_set_decl(&mut self, r: &raw::RuleSetDecl) -> RuleSetDecl<'ir> {
        let id = self.resolver.def_id(r.id);
        let name = self.lower_ident(&r.name);
        let span = self.lower_span(&r.span);
        let ext = r.ext;
        let base = if r.ext.is_some() {
            self.resolver.get_res(r.id)
        } else {
            None
        };
        let params = self
            .arena
            .alloc_from_iter(r.params.iter().map(|p| self.lower_cost_param(p)));
        // An invalid stage name was already reported by the resolver.
        let stage = r.stage.as_ref().map(|s| {
            (
                self.lower_span(&s.span),
                Stage::parse(self.cx.interner.get(s.node)).unwrap_or(Stage::HISTORY),
            )
        });
        let guards = self
            .arena
            .alloc_from_iter(r.guards.iter().map(|g| self.lower_path(&g.path, g.id)));
        let computes: Vec<Compute<'ir>> = r
            .computes
            .iter()
            .map(|c| Compute {
                span: self.lower_span(&c.span),
                var: self.arena.alloc(self.lower_expr(&c.var)),
                loops: {
                    let loops: Vec<ForLoop<'ir>> =
                        c.loops.iter().map(|l| self.lower_for_loop(l)).collect();
                    self.arena.alloc_from_iter(loops)
                },
                cond: c
                    .cond
                    .as_ref()
                    .map(|e| &*self.arena.alloc(self.lower_expr(e))),
                value: self.arena.alloc(self.lower_expr(&c.value)),
            })
            .collect();
        let computes = self.arena.alloc_from_iter(computes);
        let instantiate = r.instantiate.as_ref().map(|i| Instantiate {
            span: self.lower_span(&i.span),
            var: self.arena.alloc(self.lower_expr(&i.var)),
            generator: self.arena.alloc(self.lower_expr(&i.generator)),
            cost: self.arena.alloc(self.lower_expr(&i.cost)),
        });
        let body = self.arena.alloc(self.lower_expr(&r.body));
        RuleSetDecl {
            id,
            name,
            span,
            ext,
            base,
            params,
            stage,
            guards,
            computes,
            instantiate,
            body,
        }
    }

    fn lower_cost_item(&mut self, c: &raw::CostItem) -> CostItem<'ir> {
        let id = self.resolver.def_id(c.id);
        let span = self.lower_span(&c.span);
        let (name, kind) = match &c.kind {
            raw::CostItemKind::Const { name, ty, value } => {
                let name = self.lower_ident(name);
                let ty = self.lower_cost_ty(ty);
                let value = self.arena.alloc(self.lower_expr(value));
                (name, CostItemKind::Const { ty, value })
            }
            raw::CostItemKind::Fn {
                name,
                params,
                ret,
                body,
            } => {
                let name = self.lower_ident(name);
                let params = self
                    .arena
                    .alloc_from_iter(params.iter().map(|p| self.lower_cost_param(p)));
                let ret = self.lower_cost_ty(ret);
                let body = self.arena.alloc(self.lower_expr(body));
                (name, CostItemKind::Fn { params, ret, body })
            }
        };
        let item = CostItem {
            id,
            span,
            name,
            kind,
        };
        self.defs.insert(id, Def::CostItem(item));
        item
    }

    fn lower_cost_param(&mut self, p: &raw::CostParam) -> CostParam<'ir> {
        let id = self.resolver.def_id(p.id);
        let span = self.lower_span(&p.span);
        let name = self.lower_ident(&p.name);
        let ty = self.lower_cost_ty(&p.ty);
        let param = CostParam { id, span, name, ty };
        self.defs.insert(id, Def::CostParam(param));
        param
    }

    fn lower_cost_ty(&mut self, t: &raw::CostTy) -> CostTy<'ir> {
        let id = self.lower_node_id(t.id);
        let span = self.lower_span(&t.span);
        let name = self.lower_ident(&t.name);
        let arg = t.arg.as_ref().map(|s| {
            let sort_ref: &'ir SortRef<'ir> = self.arena.alloc(self.lower_sort_ref(s));
            sort_ref
        });
        CostTy {
            id,
            span,
            name,
            arg,
        }
    }

    fn lower_expr(&mut self, e: &raw::Expr) -> Expr<'ir> {
        let id = self.lower_node_id(e.id);
        let span = self.lower_span(&e.span);
        let kind = match &e.kind {
            raw::ExprKind::Int(i) => ExprKind::Int(*i),
            raw::ExprKind::Float(f) => ExprKind::Float(*f),
            raw::ExprKind::Top => ExprKind::Top,
            raw::ExprKind::Path(path) => {
                ExprKind::Path(self.arena.alloc(self.lower_path(path, e.id)))
            }
            raw::ExprKind::Call(path, args) => ExprKind::Call(
                self.arena.alloc(self.lower_path(path, e.id)),
                self.arena
                    .alloc_from_iter(args.iter().map(|a| self.lower_call_arg(a))),
            ),
            raw::ExprKind::Unary(op, x) => {
                ExprKind::Unary(*op, self.arena.alloc(self.lower_expr(x)))
            }
            raw::ExprKind::Binary(op, a, b) => ExprKind::Binary(
                *op,
                self.arena.alloc(self.lower_expr(a)),
                self.arena.alloc(self.lower_expr(b)),
            ),
            raw::ExprKind::If(c, a, b) => ExprKind::If(
                self.arena.alloc(self.lower_expr(c)),
                self.arena.alloc(self.lower_expr(a)),
                self.arena.alloc(self.lower_expr(b)),
            ),
            raw::ExprKind::Let(def_node, name, value, body) => {
                let def = self.resolver.def_id(*def_node);
                let name = self.lower_ident(name);
                self.defs.insert(def, Def::CostLocal(name));
                ExprKind::Let {
                    def,
                    name,
                    value: self.arena.alloc(self.lower_expr(value)),
                    body: self.arena.alloc(self.lower_expr(body)),
                }
            }
        };
        Expr { id, span, kind }
    }

    fn lower_for_loop(&mut self, l: &raw::ForLoop) -> ForLoop<'ir> {
        let def = self.resolver.def_id(l.id);
        let var = self.lower_ident(&l.var);
        self.defs.insert(def, Def::CostLocal(var));
        ForLoop {
            def,
            span: self.lower_span(&l.span),
            var,
            generator: self.arena.alloc(self.lower_expr(&l.generator)),
        }
    }

    fn lower_call_arg(&mut self, a: &raw::CallArg) -> CallArg<'ir> {
        match a {
            raw::CallArg::Expr(e) => CallArg::Expr(self.lower_expr(e)),
            raw::CallArg::Binder(b) => {
                let def = self.resolver.def_id(b.id);
                let span = self.lower_span(&b.span);
                let var = self.lower_ident(&b.var);
                self.defs.insert(def, Def::CostLocal(var));
                let generator = self.arena.alloc(self.lower_expr(&b.generator));
                let body = self.arena.alloc(self.lower_expr(&b.body));
                CallArg::Binder(Binder {
                    def,
                    span,
                    var,
                    generator,
                    body,
                })
            }
        }
    }
}
