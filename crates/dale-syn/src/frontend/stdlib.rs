//! The standard library: the theories in `crates/dale-syn/std/`, one per file and named like it,
//! compiled into the front end.
//!
//! Every file other than the library's own can reach them through the reserved module name
//! `std`, e.g. `\use std::Prop::*;` or `std::Prop::and` in a term. The loader adds a module `std`
//! as the first item of the main file, holding the library theories the program names (with
//! the ones they use in turn), in the order of [`THEORIES`]. Being the first item, it is visible
//! everywhere below it, nested modules included. A program that never says `std::` gets no
//! `std` module, so it does not pick up the library's rules.
//!
//! Within the library the theories are siblings in that one module, so they name each other by
//! their bare names (`\use Prop::*;`), never through `std::`. As everywhere, scoping is top to
//! bottom: a library theory can only use the ones before it in [`THEORIES`].

use std::{collections::BTreeSet, path::PathBuf};

use dale_util::symbol::Symbol;

use super::{Loader, Phase};
use crate::raw_theory::{
    self, File, Ident, Module, ModuleItem, Span, Theory, UseTree, UseTreeKind, Visit,
};

/// The reserved name of the standard library module.
pub const STD: &str = "std";

/// A theory of the standard library.
#[derive(Debug, Clone, Copy)]
pub struct StdTheory {
    /// The name of the theory, which is also the name of its file.
    pub name: &'static str,
    /// Where the file is in the source tree; shown in diagnostics.
    pub path: &'static str,
    pub text: &'static str,
}

macro_rules! std_theories {
    ($($name:literal),* $(,)?) => {
        &[$(StdTheory {
            name: $name,
            path: concat!(env!("CARGO_MANIFEST_DIR"), "/std/", $name, ".dale"),
            text: include_str!(concat!("../../std/", $name, ".dale")),
        }),*]
    };
}

/// The library, in the order its theories are declared in the `std` module: a theory can only
/// use the ones before it.
pub const THEORIES: &[StdTheory] =
    std_theories!["Prop", "FOL", "IfThenElse", "Eq", "Bool", "Int", "RFOL"];

/// The paths that can name a theory (or something in one), with the declarations of modules and
/// theories, in some items.
#[derive(Default)]
struct Refs {
    /// Paths of at least two segments, and the full paths of `\use` leaves.
    paths: Vec<Vec<Ident>>,
    /// Names of declared theories and modules.
    decls: Vec<Ident>,
}

impl Refs {
    fn of(items: &[ModuleItem]) -> Refs {
        let mut r = Refs::default();
        for i in items {
            r.visit_module_item(i);
        }
        r
    }

    fn use_tree(&mut self, tree: &UseTree, prefix: &mut Vec<Ident>) {
        let len = prefix.len();
        prefix.extend(tree.prefix.segments.iter().map(|s| s.ident));
        match &tree.kind {
            UseTreeKind::Nested { items, .. } => {
                for (t, _) in items {
                    self.use_tree(t, prefix);
                }
            }
            UseTreeKind::Simple(_) | UseTreeKind::Glob => self.paths.push(prefix.clone()),
        }
        prefix.truncate(len);
    }
}

impl<'ast> Visit<'ast> for Refs {
    fn visit_module(&mut self, x: &'ast Module) {
        self.decls.push(x.name);
        raw_theory::visit_module(self, x);
    }

    fn visit_theory(&mut self, x: &'ast Theory) {
        self.decls.push(x.name);
        raw_theory::visit_theory(self, x);
    }

    fn visit_use_tree(&mut self, x: &'ast UseTree) {
        self.use_tree(x, &mut Vec::new());
    }

    fn visit_path(&mut self, x: &'ast raw_theory::Path) {
        if x.segments.len() > 1 {
            self.paths
                .push(x.segments.iter().map(|s| s.ident).collect());
        }
    }
}

impl Loader {
    /// Adds the `std` module to the main file if any of its items names it, with the library
    /// theories that are needed. Reports declarations of the reserved name, and library files
    /// that say `std::`.
    pub(super) fn load_std(&mut self, file: &mut File) {
        let std = self.pcx.intern(STD);
        let names: Vec<Symbol> = THEORIES.iter().map(|t| self.pcx.intern(t.name)).collect();
        let refs = Refs::of(&file.items);
        for d in refs.decls.iter().filter(|d| d.node == std) {
            let span = Some(self.sources.to_span(d.span));
            let msg = format!("`{STD}` is reserved for the standard library");
            self.error(Phase::Load, msg, span);
        }

        let mut first = None;
        let mut queue = Vec::new();
        for p in refs.paths.iter().filter(|p| p[0].node == std) {
            first.get_or_insert(p[0].span);
            match p.get(1) {
                // `std::Name...`: only that theory (if there is one: otherwise name resolution
                // reports it).
                Some(n) => queue.extend(names.iter().position(|s| *s == n.node)),
                // `\use std::*;` and the like name the module itself, which name resolution
                // rejects; it gets the whole library to say so.
                None => queue.extend(0..THEORIES.len()),
            }
        }
        let Some(first) = first else {
            return;
        };

        let mut parsed: Vec<Option<Vec<ModuleItem>>> = vec![None; THEORIES.len()];
        let mut seen = BTreeSet::new();
        while let Some(i) = queue.pop() {
            if !seen.insert(i) {
                continue;
            }
            let t = THEORIES[i];
            let Some(f) = self.parse_source(PathBuf::from(t.path), t.text.to_string()) else {
                continue;
            };
            let refs = Refs::of(&f.items);
            for p in &refs.paths {
                if p[0].node == std {
                    let span = Some(self.sources.to_span(p[0].span));
                    let msg = format!(
                        "the standard library cannot use `{STD}::`: its theories name each \
                         other by their bare names"
                    );
                    self.error(Phase::Load, msg, span);
                } else {
                    queue.extend(names.iter().position(|s| *s == p[0].node));
                }
            }
            parsed[i] = Some(f.items);
        }

        let module = Module {
            id: self.pcx.id(),
            name: Ident::new(std, first),
            span: Span(first.0, first.0),
            external: false,
            items: parsed.into_iter().flatten().flatten().collect(),
        };
        file.items.insert(0, ModuleItem::Module(module));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_file_is_listed() {
        let dir = concat!(env!("CARGO_MANIFEST_DIR"), "/std");
        let mut files: Vec<String> = std::fs::read_dir(dir)
            .unwrap()
            .filter_map(|e| {
                let name = e.unwrap().file_name().into_string().unwrap();
                name.strip_suffix(".dale").map(str::to_string)
            })
            .collect();
        files.sort();
        let mut listed: Vec<_> = THEORIES.iter().map(|t| t.name.to_string()).collect();
        listed.sort();
        assert_eq!(
            files, listed,
            "every file in {dir} must be listed in `THEORIES`"
        );
    }

    #[test]
    fn every_file_is_one_theory_of_its_name() {
        for t in THEORIES {
            let mut pcx = crate::ParserCtx::new();
            let f = crate::dl_theory::FileParser::new()
                .parse(&mut pcx, t.text)
                .unwrap_or_else(|e| panic!("{}: {e}", t.path));
            let [ModuleItem::Theory(th)] = &f.items[..] else {
                panic!("{}: not exactly one theory", t.path);
            };
            assert_eq!(t.name, pcx.get_symbol(th.name.node), "{}", t.path);
        }
    }
}
