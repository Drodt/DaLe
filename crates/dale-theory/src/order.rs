//! Lowering the `\termorder` blocks of all theories into one [`TermOrder`].
//!
//! Declarations are relative: `\literal a, b < c < d;` makes every element of a group smaller
//! than every element of the next group, and `\sort bool;` (a single group) only puts `bool`
//! into the class of declared sorts.
//!
//! * **Locality:** in every declared pair, at least one side must be declared by the theory the
//!   `\termorder` block is in; a single group may only name the theory's own symbols. So a theory
//!   can only place its own symbols relative to those it sees, and never orders two symbols of
//!   other theories against each other.
//! * **Cycles:** theories are read in file order (a theory after those it uses), and a pair that
//!   closes a cycle with the pairs declared so far is an error.
//!
//! The declared pairs of each class (operators of `\literal`, sorts of `\sort`) are then
//! extended to a total order: whenever two symbols are not related by the pairs, the default
//! decides (operators: arity, then name; sorts: name). See [`TermOrder`] for how the classes
//! enter the precedence.

use std::cmp::Reverse;
use std::collections::BinaryHeap;

use dale_util::hash::{FxMap, FxSet};

use dale_logic::{OpDeclId, Signature, SortDeclId, TermOrder};
use dale_syn::Parsed;
use dale_syn::ir::{DefId, DefKind, ItemKind, Path, Res, TermOrderKind};

use crate::Diag;

pub(crate) fn lower_order(
    parsed: &Parsed,
    sig: &Signature,
    sorts: &FxMap<DefId, SortDeclId>,
    ops: &FxMap<DefId, OpDeclId>,
) -> Result<TermOrder, Vec<Diag>> {
    let name = |s| parsed.interner.get(s);
    let n_ops = sig.op_decls().count();
    let n_sorts = sig.sort_decls().count();

    // name ranks of the operators: equal names, equal ranks
    let mut by_name: Vec<OpDeclId> = sig.op_decls().map(|(id, _)| id).collect();
    by_name.sort_by_key(|o| name(sig.op_decl(*o).name));
    let mut op_names = vec![0u32; n_ops];
    let mut rank = 0;
    for (i, o) in by_name.iter().enumerate() {
        if i > 0 && name(sig.op_decl(by_name[i - 1]).name) != name(sig.op_decl(*o).name) {
            rank = i as u32;
        }
        op_names[o.index()] = rank;
    }

    let mut lits = Graph::new(n_ops);
    let mut srts = Graph::new(n_sorts);
    let mut diags = Vec::new();
    let map = parsed.map;
    for th in map.file.theories() {
        let items: Vec<_> = th.items.iter().map(|id| map.items[id]).collect();
        let mut own: FxSet<DefId> = FxSet::default();
        for item in &items {
            match item.kind {
                ItemKind::Sorts(ds) => own.extend(ds.iter().map(|d| d.id)),
                ItemKind::Operators(ds) => own.extend(ds.iter().map(|d| d.id)),
                ItemKind::Functions(ds) => own.extend(ds.iter().map(|d| d.id)),
                ItemKind::Predicates(ds) => own.extend(ds.iter().map(|d| d.id)),
                _ => {}
            }
        }
        let theory = name(th.name.name);
        for item in &items {
            let ItemKind::TermOrder(decls) = item.kind else {
                continue;
            };
            for d in decls {
                let (graph, what) = match d.kind {
                    TermOrderKind::Literal => (&mut lits, "an operator"),
                    TermOrderKind::Sort => (&mut srts, "a sort"),
                };
                // the groups as (node, own, path)
                let mut groups: Vec<Vec<(usize, bool, &Path)>> = Vec::new();
                let mut ok = true;
                for g in d.groups {
                    let mut out = Vec::new();
                    for p in *g {
                        let node = match (d.kind, p.res) {
                            (
                                TermOrderKind::Literal,
                                Res::Def(DefKind::Operator | DefKind::Fn | DefKind::Pred, def),
                            ) => ops.get(&def).map(|o| (o.index(), def)),
                            (TermOrderKind::Sort, Res::Def(DefKind::Sort, def)) => {
                                sorts.get(&def).map(|s| (s.index(), def))
                            }
                            _ => None,
                        };
                        match node {
                            Some((n, def)) => out.push((n, own.contains(&def), p)),
                            None => {
                                // unresolved paths were reported by the front end
                                if p.res != Res::Err {
                                    diags.push(Diag::new(
                                        Some(p.span),
                                        format!(
                                            "`{}` is not {what} of the signature",
                                            path_name(parsed, p)
                                        ),
                                    ));
                                }
                                ok = false;
                            }
                        }
                    }
                    groups.push(out);
                }
                if !ok {
                    continue;
                }
                for g in &groups {
                    for &(n, _, _) in g {
                        graph.add_node(n);
                    }
                }
                if let [g] = &groups[..] {
                    for &(_, own, p) in g {
                        if !own {
                            diags.push(Diag::new(
                                Some(p.span),
                                format!(
                                    "`{}` is not declared by theory `{theory}`; a theory can only add its own symbols to the term order",
                                    path_name(parsed, p)
                                ),
                            ));
                        }
                    }
                    continue;
                }
                for w in groups.windows(2) {
                    for &(x, own_x, px) in &w[0] {
                        for &(y, own_y, py) in &w[1] {
                            let pair =
                                format!("`{} < {}`", path_name(parsed, px), path_name(parsed, py));
                            if !own_x && !own_y {
                                diags.push(Diag::new(
                                    Some(d.span),
                                    format!(
                                        "{pair}: neither side is declared by theory `{theory}`; a theory can only order its own symbols against others"
                                    ),
                                ));
                            } else if x == y || graph.reaches(y, x) {
                                diags.push(Diag::new(
                                    Some(d.span),
                                    format!("{pair} closes a cycle in the term order"),
                                ));
                            } else {
                                graph.add_edge(x, y);
                            }
                        }
                    }
                }
            }
        }
    }
    if !diags.is_empty() {
        return Err(diags);
    }

    let literals: Vec<OpDeclId> = lits
        .linearize(|n| {
            let d = sig.op_decl(OpDeclId::from_usize(n));
            (d.args.len(), op_names[n], n)
        })
        .into_iter()
        .map(OpDeclId::from_usize)
        .collect();
    let sort_order: Vec<SortDeclId> = srts
        .linearize(|n| (name(sig.sort_decl(SortDeclId::from_usize(n)).name), n))
        .into_iter()
        .map(SortDeclId::from_usize)
        .collect();
    Ok(TermOrder::new(sig, &literals, &sort_order, &op_names))
}

fn path_name(parsed: &Parsed, p: &Path) -> String {
    p.segments
        .iter()
        .map(|s| parsed.interner.get(s.ident.name))
        .collect::<Vec<_>>()
        .join("::")
}

/// The declared pairs of one class, over the indices of the declarations.
struct Graph {
    /// Nodes in the class, in the order they were first named.
    nodes: Vec<usize>,
    member: Vec<bool>,
    succ: Vec<Vec<usize>>,
}

impl Graph {
    fn new(n: usize) -> Self {
        Graph {
            nodes: Vec::new(),
            member: vec![false; n],
            succ: vec![Vec::new(); n],
        }
    }

    fn add_node(&mut self, n: usize) {
        if !self.member[n] {
            self.member[n] = true;
            self.nodes.push(n);
        }
    }

    fn add_edge(&mut self, x: usize, y: usize) {
        if !self.succ[x].contains(&y) {
            self.succ[x].push(y);
        }
    }

    /// There is a path from `x` to `y` (`x < ... < y`).
    fn reaches(&self, x: usize, y: usize) -> bool {
        let mut seen = vec![false; self.member.len()];
        let mut stack = vec![x];
        while let Some(n) = stack.pop() {
            if n == y {
                return true;
            }
            if !std::mem::replace(&mut seen[n], true) {
                stack.extend(&self.succ[n]);
            }
        }
        false
    }

    /// A total order of the nodes that extends the pairs, smallest first: among the nodes all of
    /// whose predecessors are placed, the one with the smallest `key` comes next.
    fn linearize<K: Ord>(&self, key: impl Fn(usize) -> K) -> Vec<usize> {
        let mut indeg = vec![0usize; self.member.len()];
        for &n in &self.nodes {
            for &m in &self.succ[n] {
                indeg[m] += 1;
            }
        }
        let mut ready: BinaryHeap<Reverse<(K, usize)>> = self
            .nodes
            .iter()
            .filter(|&&n| indeg[n] == 0)
            .map(|&n| Reverse((key(n), n)))
            .collect();
        let mut out = Vec::with_capacity(self.nodes.len());
        while let Some(Reverse((_, n))) = ready.pop() {
            out.push(n);
            for &m in &self.succ[n] {
                indeg[m] -= 1;
                if indeg[m] == 0 {
                    ready.push(Reverse((key(m), m)));
                }
            }
        }
        out
    }
}
