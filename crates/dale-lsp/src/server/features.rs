//! Rename, document highlights, document and workspace symbols and code lenses.
//!
//! A declaration is identified across the analyses of the open documents by the place of its
//! name (the file, after resolving symbolic links, and the offsets): every open document is
//! analyzed on its own, so a declaration in a module file or in the library is a different
//! symbol in each analysis that loads it. Rename and the reference counts of code lenses take
//! the names of all analyses that know the declaration, so that renaming in a module file also
//! renames the uses in an open file that loads it.

use std::{
    collections::{HashMap, HashSet},
    fs,
    path::{Path, PathBuf},
};

use dale_syn::{
    Analysis, OutlineKind, OutlineNode, SymbolInfo, SymbolKind, frontend::stdlib, ir::FileId,
    ir::Span,
};
use lsp_types::{
    CodeLens, Command, DocumentHighlight, DocumentHighlightKind, DocumentSymbol, Location, OneOf,
    PrepareRenameResponse, Range, SymbolKind as LspKind, TextDocumentPositionParams, TextEdit, Uri,
    WorkspaceEdit, WorkspaceSymbol,
};
use serde_json::json;

use super::{Doc, Server};
use crate::text::LineIndex;

/// The words of the grammar that are not names (`dl_theory.lalrpop`); keywords with a
/// backslash (`\rules`) cannot be names anyway.
pub const RESERVED: &[&str] = &[
    "as",
    "const",
    "else",
    "extend",
    "fn",
    "for",
    "from",
    "guard",
    "if",
    "in",
    "instantiate",
    "let",
    "override",
    "top",
];

/// The command of the client that shows a list of locations (`editor.action.showReferences`
/// with its arguments converted to the types of the editor), see `extension.ts`.
pub const SHOW_REFERENCES: &str = "dale.showReferences";

/// The most symbols a workspace symbol query returns.
const MAX_WORKSPACE_SYMBOLS: usize = 500;

/// Whether `name` is a name of DaLe: `[a-zA-Z][a-zA-Z0-9_]*` or `_[a-zA-Z0-9]+`, and not a
/// keyword.
pub fn is_identifier(name: &str) -> bool {
    let mut chars = name.chars();
    let ok = match chars.next() {
        Some(c) if c.is_ascii_alphabetic() => chars.all(|c| c.is_ascii_alphanumeric() || c == '_'),
        Some('_') => {
            let rest = chars.as_str();
            !rest.is_empty() && rest.chars().all(|c| c.is_ascii_alphanumeric())
        }
        _ => false,
    };
    ok && !RESERVED.contains(&name)
}

/// A file (resolved) and a span in it: identifies a name across analyses.
type Key = (PathBuf, usize, usize);

fn canon(p: &Path) -> PathBuf {
    fs::canonicalize(p).unwrap_or_else(|_| p.to_path_buf())
}

/// An analysis with what it takes to find a declaration in it and the names that refer to it.
struct Index<'a> {
    a: &'a Analysis,
    paths: HashMap<FileId, PathBuf>,
    /// Declarations by the place of their name.
    by_def: HashMap<Key, usize>,
    /// The references (indices into `a.references`) to each symbol.
    refs: Vec<Vec<usize>>,
    /// The rules by file: `(start, end, symbol)` of their declarations.
    rules: HashMap<FileId, Vec<(usize, usize, usize)>>,
}

impl<'a> Index<'a> {
    fn new(a: &'a Analysis) -> Self {
        let paths: HashMap<FileId, PathBuf> = a
            .sources
            .files()
            .map(|(id, f)| (id, canon(&f.path)))
            .collect();
        let mut by_def = HashMap::new();
        let mut rules: HashMap<FileId, Vec<(usize, usize, usize)>> = HashMap::new();
        for (i, s) in a.symbols.iter().enumerate() {
            if let Some(d) = s.def
                && let Some(p) = paths.get(&d.file)
            {
                by_def.entry((p.clone(), d.start, d.end)).or_insert(i);
            }
            if s.kind == SymbolKind::Rule
                && let Some(d) = s.decl
            {
                rules.entry(d.file).or_default().push((d.start, d.end, i));
            }
        }
        let mut refs = vec![Vec::new(); a.symbols.len()];
        for (i, r) in a.references.iter().enumerate() {
            refs[r.symbol].push(i);
        }
        Index {
            a,
            paths,
            by_def,
            refs,
            rules,
        }
    }

    fn key(&self, span: Span) -> Option<Key> {
        Some((self.paths.get(&span.file)?.clone(), span.start, span.end))
    }

    /// The key of the declaration of a symbol.
    fn def_key(&self, symbol: usize) -> Option<Key> {
        self.key(self.a.symbols[symbol].def?)
    }

    /// The symbol declared at `key`, in this analysis.
    fn symbol(&self, key: &Key) -> Option<usize> {
        self.by_def.get(key).copied()
    }

    /// The rule whose declaration contains the span.
    fn rule_around(&self, span: Span) -> Option<usize> {
        self.rules
            .get(&span.file)?
            .iter()
            .find(|(s, e, _)| *s <= span.start && span.end <= *e)
            .map(|(_, _, i)| *i)
    }
}

/// A name found in one of the analyses.
#[derive(Clone, Copy)]
struct Occurrence<'a> {
    a: &'a Analysis,
    span: Span,
    is_def: bool,
}

impl Occurrence<'_> {
    fn text(&self) -> &str {
        self.a.sources.snippet(self.span)
    }
}

/// The kinds of declarations that the workspace symbols, the code lenses and rename of a
/// library check deal with: no parameters, locals and schema variables.
fn is_declaration(kind: SymbolKind) -> bool {
    matches!(
        kind,
        SymbolKind::Module
            | SymbolKind::Theory
            | SymbolKind::Sort
            | SymbolKind::Operator
            | SymbolKind::Function
            | SymbolKind::Predicate
            | SymbolKind::Rule
            | SymbolKind::RuleSet
            | SymbolKind::CostConst
            | SymbolKind::CostFn
            | SymbolKind::Option
    )
}

pub fn lsp_kind(kind: OutlineKind) -> LspKind {
    match kind {
        OutlineKind::Problem => LspKind::OBJECT,
        OutlineKind::Section => LspKind::NAMESPACE,
        OutlineKind::Entry => LspKind::FIELD,
        OutlineKind::Symbol(k) => symbol_kind(k),
    }
}

fn symbol_kind(kind: SymbolKind) -> LspKind {
    match kind {
        SymbolKind::Module => LspKind::MODULE,
        SymbolKind::Theory => LspKind::CLASS,
        SymbolKind::Sort => LspKind::STRUCT,
        SymbolKind::Operator => LspKind::OPERATOR,
        SymbolKind::Function | SymbolKind::Predicate | SymbolKind::CostFn => LspKind::FUNCTION,
        SymbolKind::SortParam => LspKind::TYPE_PARAMETER,
        SymbolKind::Rule => LspKind::METHOD,
        SymbolKind::SchemaVar | SymbolKind::CostParam | SymbolKind::CostLocal => LspKind::VARIABLE,
        SymbolKind::RuleSet => LspKind::EVENT,
        SymbolKind::CostConst => LspKind::CONSTANT,
        SymbolKind::Option => LspKind::ENUM,
        SymbolKind::OptionValue => LspKind::ENUM_MEMBER,
        SymbolKind::Builtin | SymbolKind::Guard => LspKind::FUNCTION,
    }
}

/// Why a symbol cannot be renamed from the document at `path`, if it cannot.
fn refuse_rename(s: &SymbolInfo, def_path: Option<&Path>, path: &Path) -> Option<String> {
    let what = s.kind.describe();
    let Some(def) = s.def else {
        return Some(format!("`{}` is a {what} of the language", s.name));
    };
    match s.kind {
        SymbolKind::Builtin | SymbolKind::Guard => {
            return Some(format!("`{}` is a {what} of the language", s.name));
        }
        // `\module Name;` is the file `Name.dale`.
        SymbolKind::Module if def.start == def.end => {
            return Some(format!(
                "the module `{}` is its file: rename the file and the `\\module` declaration",
                s.name
            ));
        }
        _ => {}
    }
    let def_path = def_path?;
    if let Some(t) = stdlib::theory_at(def_path) {
        if s.kind == SymbolKind::Theory {
            return Some(format!(
                "`{}` is a theory of the standard library: its name is its file",
                s.name
            ));
        }
        if stdlib::theory_at(path).is_none() {
            return Some(format!(
                "`{}` is declared in the standard library (`std::{}`); open {} to rename it there",
                s.name,
                t.name,
                def_path.display()
            ));
        }
    }
    None
}

impl Server {
    fn doc(&self, uri: &Uri) -> Option<&Doc> {
        self.docs.iter().find(|d| &d.uri == uri)
    }

    fn indexes(&self) -> Vec<Index<'_>> {
        self.docs
            .iter()
            .filter_map(|d| d.analysis.as_ref())
            .map(Index::new)
            .collect()
    }

    /// All names in the analyses that refer to the declaration at `key`, without duplicates.
    fn occurrences<'a>(&self, indexes: &[Index<'a>], key: &Key) -> Vec<Occurrence<'a>> {
        let mut seen = HashSet::new();
        let mut out = Vec::new();
        for ix in indexes {
            let Some(sym) = ix.symbol(key) else {
                continue;
            };
            for &i in &ix.refs[sym] {
                let r = ix.a.references[i];
                if let Some(k) = ix.key(r.span)
                    && seen.insert(k)
                {
                    out.push(Occurrence {
                        a: ix.a,
                        span: r.span,
                        is_def: r.is_def,
                    });
                }
            }
        }
        out
    }

    // ------------------------------------------------------------------------------------------
    // Rename
    // ------------------------------------------------------------------------------------------

    /// The name to rename at the position: its range and text. `Ok(None)` if there is no name;
    /// an error says why the name cannot be renamed.
    pub fn prepare_rename(
        &self,
        pos: &TextDocumentPositionParams,
    ) -> Result<Option<PrepareRenameResponse>, String> {
        let Some((a, r)) = self.lookup(pos) else {
            return Ok(None);
        };
        let doc = self.doc(&pos.text_document.uri).ok_or("unknown document")?;
        let s = &a.symbols[r.symbol];
        let def_path = s
            .def
            .and_then(|d| a.sources.file(d.file))
            .map(|f| f.path.as_path());
        if let Some(why) = refuse_rename(s, def_path, &doc.path) {
            return Err(format!("Cannot rename: {why}."));
        }
        let range = self
            .range(a, r.span.file, r.span.start, r.span.end)
            .ok_or("no range")?;
        Ok(Some(PrepareRenameResponse::RangeWithPlaceholder {
            range,
            placeholder: a.sources.snippet(r.span).to_string(),
        }))
    }

    /// The edits that rename the name at the position to `new_name`, in all files of the
    /// analyses of the open documents.
    ///
    /// A name imported under another name (`\use T::c as d;`) has two sets of names: renaming
    /// `d` renames the alias and its uses (in the files where `d` is used); renaming `c` renames
    /// the declaration and the names spelled `c`, so that `as d` keeps the uses of `d` valid.
    // `WorkspaceEdit::changes` is keyed by `Uri`.
    #[allow(clippy::mutable_key_type)]
    pub fn rename(
        &self,
        pos: &TextDocumentPositionParams,
        new_name: &str,
    ) -> Result<Option<WorkspaceEdit>, String> {
        if !is_identifier(new_name) {
            return Err(format!(
                "`{new_name}` is not a name: names match `[a-zA-Z][a-zA-Z0-9_]*` or \
                 `_[a-zA-Z0-9]+` and are not keywords ({})",
                RESERVED.join(", ")
            ));
        }
        if self.prepare_rename(pos)?.is_none() {
            return Ok(None);
        }
        let (a, r) = self.lookup(pos).ok_or("no name here")?;
        let old = a.sources.snippet(r.span).to_string();
        let s = &a.symbols[r.symbol];
        let alias = old != s.name;
        let indexes = self.indexes();
        let here = Index::new(a);
        let key = here
            .def_key(r.symbol)
            .ok_or("the declaration is not in a file")?;
        let alias_file = here.paths.get(&r.span.file).cloned();

        let mut edits: HashMap<PathBuf, Vec<(usize, usize)>> = HashMap::new();
        for o in self.occurrences(&indexes, &key) {
            if o.text() != old {
                continue;
            }
            let Some(file) = o.a.sources.file(o.span.file) else {
                continue;
            };
            if alias && Some(canon(&file.path)) != alias_file {
                continue;
            }
            edits
                .entry(file.path.clone())
                .or_default()
                .push((o.span.start, o.span.end));
        }

        let mut changes: HashMap<Uri, Vec<TextEdit>> = HashMap::new();
        for (path, spans) in edits {
            // The open buffer, else the file on disk (a file that is neither, such as the
            // made-up main file of a library check, has nothing to rename).
            let text = match self.docs.iter().find(|d| super::same_file(&d.path, &path)) {
                Some(d) => d.text.clone(),
                None => match fs::read_to_string(&path) {
                    Ok(t) => t,
                    Err(_) => continue,
                },
            };
            let idx = LineIndex::new(&text);
            let mut list = Vec::new();
            for (start, end) in spans {
                if text.get(start..end) != Some(old.as_str()) {
                    return Err(format!(
                        "{} changed since it was analyzed; try again",
                        path.display()
                    ));
                }
                list.push(TextEdit {
                    range: idx.range(start, end),
                    new_text: new_name.to_string(),
                });
            }
            list.sort_by_key(|e| (e.range.start.line, e.range.start.character));
            let uri = self.uri_of(&path).ok_or("no URI for a file")?;
            changes.insert(uri, list);
        }
        Ok(Some(WorkspaceEdit {
            changes: Some(changes),
            ..Default::default()
        }))
    }

    // ------------------------------------------------------------------------------------------
    // Highlights
    // ------------------------------------------------------------------------------------------

    /// The names in the document that refer to the same declaration as the name at the
    /// position: the declaration is written, the others are read.
    pub fn highlights(&self, pos: &TextDocumentPositionParams) -> Option<Vec<DocumentHighlight>> {
        let (a, r) = self.lookup(pos)?;
        let file = r.span.file;
        let text = &a.sources.file(file)?.text;
        let idx = LineIndex::new(text);
        Some(
            a.references_to(r.symbol)
                .filter(|o| o.span.file == file)
                .map(|o| DocumentHighlight {
                    range: idx.range(o.span.start, o.span.end),
                    kind: Some(if o.is_def {
                        DocumentHighlightKind::WRITE
                    } else {
                        DocumentHighlightKind::READ
                    }),
                })
                .collect(),
        )
    }

    // ------------------------------------------------------------------------------------------
    // Symbols
    // ------------------------------------------------------------------------------------------

    /// The outline of the document: its modules, theories and problem, their blocks and the
    /// declarations in them.
    pub fn document_symbols(&self, uri: &Uri) -> Option<Vec<DocumentSymbol>> {
        let doc = self.doc(uri)?;
        let a = doc.analysis.as_ref()?;
        let file = a.file_id(&doc.path)?;
        let idx = LineIndex::new(&a.sources.file(file)?.text);
        let mut out = Vec::new();
        for n in &a.outline {
            outline(n, file, &idx, &mut out);
        }
        Some(out)
    }

    /// The declarations of all analyzed files (the open documents and the files and library
    /// theories they load) whose names match the query: all its characters in order, ignoring
    /// case. Exact matches come first, then prefixes, then substrings.
    pub fn workspace_symbols(&self, query: &str) -> Vec<WorkspaceSymbol> {
        let query = query.to_lowercase();
        let mut seen = HashSet::new();
        let mut found = Vec::new();
        for ix in self.indexes() {
            for (i, s) in ix.a.symbols.iter().enumerate() {
                if !is_declaration(s.kind) {
                    continue;
                }
                let Some(def) = s.def else {
                    continue;
                };
                let Some(rank) = fuzzy_rank(&s.name.to_lowercase(), &query) else {
                    continue;
                };
                let Some(key) = ix.def_key(i) else {
                    continue;
                };
                if !seen.insert(key) {
                    continue;
                }
                let Some(location) = self.location(ix.a, def) else {
                    continue;
                };
                found.push((
                    rank,
                    s.name.clone(),
                    WorkspaceSymbol {
                        name: s.name.clone(),
                        kind: symbol_kind(s.kind),
                        tags: None,
                        container_name: s.container.as_ref().map(|c| c.replace('`', "")),
                        location: OneOf::Left(location),
                        data: None,
                    },
                ));
            }
        }
        found.sort_by(|x, y| (x.0, &x.1).cmp(&(y.0, &y.1)));
        found
            .into_iter()
            .take(MAX_WORKSPACE_SYMBOLS)
            .map(|(_, _, s)| s)
            .collect()
    }

    // ------------------------------------------------------------------------------------------
    // Code lenses
    // ------------------------------------------------------------------------------------------

    /// Above each declaration of the document: the number of its references (in all analyzed
    /// files); above each ruleset also the rules that name it in `\rulesets(..)`. A click shows
    /// them ([`SHOW_REFERENCES`]).
    pub fn code_lenses(&self, uri: &Uri) -> Option<Vec<CodeLens>> {
        let doc = self.doc(uri)?;
        let a = doc.analysis.as_ref()?;
        let file = a.file_id(&doc.path)?;
        let idx = LineIndex::new(&a.sources.file(file)?.text);
        let indexes = self.indexes();
        let here = Index::new(a);
        let mut out = Vec::new();
        for (i, s) in a.symbols.iter().enumerate() {
            let Some(def) = s.def else {
                continue;
            };
            // Not on `\module Name;` (whose name is the start of its file).
            if def.file != file || def.start == def.end || !is_declaration(s.kind) {
                continue;
            }
            let Some(key) = here.def_key(i) else {
                continue;
            };
            let range = idx.range(def.start, def.end);
            let occurrences = self.occurrences(&indexes, &key);
            let uses: Vec<Location> = occurrences
                .iter()
                .filter(|o| !o.is_def)
                .filter_map(|o| self.location(o.a, o.span))
                .collect();
            let n = uses.len();
            let title = format!("{n} reference{}", if n == 1 { "" } else { "s" });
            out.push(lens(uri, range, title, uses));

            if s.kind == SymbolKind::RuleSet {
                let mut seen = HashSet::new();
                let mut rules = Vec::new();
                for o in occurrences.iter().filter(|o| !o.is_def) {
                    let ix = indexes
                        .iter()
                        .find(|ix| std::ptr::eq(ix.a, o.a))
                        .unwrap_or(&here);
                    let Some(rule) = ix.rule_around(o.span) else {
                        continue;
                    };
                    let Some(rule_def) = ix.a.symbols[rule].def else {
                        continue;
                    };
                    if ix.key(rule_def).is_some_and(|k| seen.insert(k))
                        && let Some(l) = self.location(ix.a, rule_def)
                    {
                        rules.push(l);
                    }
                }
                let k = rules.len();
                let title = format!("used by {k} rule{}", if k == 1 { "" } else { "s" });
                out.push(lens(uri, range, title, rules));
            }
        }
        Some(out)
    }
}

/// A lens that shows the locations; without a command if there are none.
fn lens(uri: &Uri, range: Range, title: String, locations: Vec<Location>) -> CodeLens {
    let command = if locations.is_empty() {
        String::new()
    } else {
        SHOW_REFERENCES.to_string()
    };
    let arguments = (!locations.is_empty()).then(|| {
        vec![
            json!(uri),
            serde_json::to_value(range.start).unwrap_or_default(),
            serde_json::to_value(&locations).unwrap_or_default(),
        ]
    });
    CodeLens {
        range,
        command: Some(Command {
            title,
            command,
            arguments,
        }),
        data: None,
    }
}

/// The document symbols of the outline node in `file`: the node, or, for a node in another
/// file, those of its children.
fn outline(n: &OutlineNode, file: FileId, idx: &LineIndex, out: &mut Vec<DocumentSymbol>) {
    let mut children = Vec::new();
    for c in &n.children {
        outline(c, file, idx, &mut children);
    }
    if n.span.file != file {
        out.extend(children);
        return;
    }
    let range = idx.range(n.span.start, n.span.end);
    let mut selection_range = idx.range(n.selection.start, n.selection.end);
    if n.selection.file != file || n.selection.start < n.span.start || n.selection.end > n.span.end
    {
        selection_range = range;
    }
    #[allow(deprecated)]
    out.push(DocumentSymbol {
        name: if n.name.is_empty() {
            "_".into()
        } else {
            n.name.clone()
        },
        detail: n.detail.clone(),
        kind: lsp_kind(n.kind),
        tags: None,
        deprecated: None,
        range,
        selection_range,
        children: Some(children),
    });
}

/// How well `name` matches `query` (both lower case): 0 equal, 1 prefix, 2 substring, 3 the
/// characters in order; `None` if not at all.
fn fuzzy_rank(name: &str, query: &str) -> Option<u8> {
    if query.is_empty() {
        return Some(3);
    }
    if name == query {
        return Some(0);
    }
    if name.starts_with(query) {
        return Some(1);
    }
    if name.contains(query) {
        return Some(2);
    }
    let mut chars = name.chars();
    query.chars().all(|q| chars.any(|c| c == q)).then_some(3)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn identifiers() {
        for ok in ["a", "Prop", "and_left", "_1", "_x2", "x_"] {
            assert!(is_identifier(ok), "{ok}");
        }
        for bad in [
            "", "_", "__", "_a_b", "1a", "a-b", "let", "in", "top", "a b", "é",
        ] {
            assert!(!is_identifier(bad), "{bad}");
        }
    }

    #[test]
    fn fuzzy() {
        assert_eq!(Some(0), fuzzy_rank("and", "and"));
        assert_eq!(Some(1), fuzzy_rank("and_left", "and"));
        assert_eq!(Some(2), fuzzy_rank("imp_and", "and"));
        assert_eq!(Some(3), fuzzy_rank("and_left", "alt"));
        assert_eq!(None, fuzzy_rank("and_left", "z"));
    }
}
