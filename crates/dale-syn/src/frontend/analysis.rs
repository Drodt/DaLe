//! Editor support: [`analyze`] runs the front end like [`parse_text`](super::parse_text), but
//! never stops early with nothing to show. It collects the diagnostics of every phase that can
//! run, and records, for every name in the program, the declaration it refers to (what go to
//! definition and hover need).
//!
//! The phases run as far as they can: a file that does not parse has only its parse error (the
//! parser does not recover); a program with resolve errors is not lowered or checked, but its
//! names are still indexed (an unresolved name just has no entry). Nothing is leaked: unlike
//! [`Parsed`](super::Parsed), an [`Analysis`] owns all of its data, so it can be recomputed on
//! every keystroke.

use std::{
    collections::HashMap,
    fs,
    path::{Path, PathBuf},
};

use dale_util::{
    arena::DroplessArena,
    hash::FxMap,
    symbol::{Interner, Symbol},
};

use super::{Diagnostic, FileSource, Loaded, Phase, Severity, SourceMap, SpanIndex, load, stdlib};
use crate::{
    check,
    cost::{self, Ty},
    ctx::{Ctx, FileTable},
    ir::{self, DefId, FileId, Res, Span},
    raw_theory::{self as raw, Visit},
    resolve::{Resolver, resolve},
};

/// What a declaration is.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SymbolKind {
    Module,
    Theory,
    Sort,
    /// Declared in `\\operators`.
    Operator,
    /// Declared in `\\functions`.
    Function,
    Predicate,
    /// A generic parameter of a declaration, or a `\\sortVar` of a rule.
    SortParam,
    Rule,
    SchemaVar,
    RuleSet,
    CostConst,
    CostFn,
    /// A parameter of a ruleset or a cost function.
    CostParam,
    /// A `let`, a binder (`sum(t in ...: ...)`) or a loop variable of an `instantiate`.
    CostLocal,
    /// An option of an `\\options` block.
    Option,
    OptionValue,
    /// A builtin function of the cost language.
    Builtin,
    /// A builtin guard (`guard no_duplicate_app;`).
    Guard,
}

impl SymbolKind {
    /// How hovers name the kind.
    pub fn describe(self) -> &'static str {
        match self {
            SymbolKind::Module => "module",
            SymbolKind::Theory => "theory",
            SymbolKind::Sort => "sort",
            SymbolKind::Operator => "operator",
            SymbolKind::Function => "function",
            SymbolKind::Predicate => "predicate",
            SymbolKind::SortParam => "sort parameter",
            SymbolKind::Rule => "rule",
            SymbolKind::SchemaVar => "schema variable",
            SymbolKind::RuleSet => "ruleset",
            SymbolKind::CostConst => "cost constant",
            SymbolKind::CostFn => "cost function",
            SymbolKind::CostParam => "parameter",
            SymbolKind::CostLocal => "local variable",
            SymbolKind::Option => "strategy option",
            SymbolKind::OptionValue => "option value",
            SymbolKind::Builtin => "builtin cost function",
            SymbolKind::Guard => "builtin guard",
        }
    }
}

/// A declaration (or a builtin) that names in the program can refer to.
#[derive(Debug, Clone)]
pub struct SymbolInfo {
    pub name: String,
    pub kind: SymbolKind,
    /// The name in the declaration; `None` for builtins and the `std` module. For a module in its
    /// own file, the start of that file.
    pub def: Option<Span>,
    /// The whole declaration, where the syntax tree has a span for it.
    pub decl: Option<Span>,
    /// Where the declaration is, as Markdown: the path of its theory in backticks
    /// (`` `std::Prop` ``), or the declaration it belongs to (``rule `and_left` ``).
    pub container: Option<String>,
    /// The declaration as source text (`\\rigid and(Formula, Formula) -> Formula`, `const CLOSE:
    /// Cost = -15000;`), possibly shortened.
    pub signature: String,
    /// The `//` comment lines right above the declaration, without the slashes.
    pub doc: Option<String>,
}

/// A name in the program and the symbol it refers to (a declaration's own name included).
#[derive(Debug, Clone, Copy)]
pub struct Reference {
    pub span: Span,
    /// Index into [`Analysis::symbols`].
    pub symbol: usize,
    /// The name of the declaration itself.
    pub is_def: bool,
}

/// The front end's view of a program, for an editor.
#[derive(Debug, Clone)]
pub struct Analysis {
    pub sources: SourceMap,
    /// The diagnostics of all phases that ran, errors and warnings.
    pub diagnostics: Vec<Diagnostic>,
    pub symbols: Vec<SymbolInfo>,
    /// Sorted by file and start.
    pub references: Vec<Reference>,
}

impl Analysis {
    /// The id of the file at `path` (compared after resolving symbolic links).
    pub fn file_id(&self, path: &Path) -> Option<FileId> {
        let canon = |p: &Path| fs::canonicalize(p).unwrap_or_else(|_| p.to_path_buf());
        let want = canon(path);
        self.sources
            .files()
            .find(|(_, f)| f.path == path || canon(&f.path) == want)
            .map(|(id, _)| id)
    }

    /// The name at the byte `offset` of `file` (a name ending at `offset` counts, so that a
    /// cursor right behind a name finds it).
    pub fn reference_at(&self, file: FileId, offset: usize) -> Option<&Reference> {
        let i = self
            .references
            .partition_point(|r| (r.span.file, r.span.start) <= (file, offset));
        self.references[..i]
            .iter()
            .rev()
            .take_while(|r| r.span.file == file)
            .find(|r| r.span.start <= offset && offset <= r.span.end)
    }

    pub fn symbol_at(&self, file: FileId, offset: usize) -> Option<&SymbolInfo> {
        self.reference_at(file, offset)
            .map(|r| &self.symbols[r.symbol])
    }

    /// All names that refer to the symbol, its declaration included.
    pub fn references_to(&self, symbol: usize) -> impl Iterator<Item = &Reference> {
        self.references.iter().filter(move |r| r.symbol == symbol)
    }

    pub fn errors(&self) -> impl Iterator<Item = &Diagnostic> {
        self.diagnostics
            .iter()
            .filter(|d| d.severity == Severity::Error)
    }
}

/// Analyzes the main file `path` with the text `text`, reading the files of its modules and the
/// library theories through `fs`.
///
/// If `path` is the file of a theory of the standard library, that theory is analyzed instead,
/// as the library is when another file names it (its siblings are visible by their bare names);
/// `text` is then taken as its text.
pub fn analyze(path: PathBuf, text: String, fs: &dyn FileSource) -> Analysis {
    with_root(path, text, fs, run)
}

/// Like [`parse_text_with`](super::parse_text_with), but a library file is parsed as
/// [`analyze`] does it: as the library theory, named by another file.
pub fn parse_with(
    path: PathBuf,
    text: String,
    fs: &dyn FileSource,
) -> Result<super::Parsed, super::Error> {
    with_root(path, text, fs, super::parse_text_with)
}

/// Calls `f` on the main file to run the front end on: `path` itself, or a file that names the
/// library theory `path` is the file of, with `text` as the text of that theory.
fn with_root<T>(
    path: PathBuf,
    text: String,
    fs: &dyn FileSource,
    f: impl FnOnce(PathBuf, String, &dyn FileSource) -> T,
) -> T {
    let Some(theory) = stdlib::theory_at(&path) else {
        return f(path, text, fs);
    };
    let fs = Override {
        inner: fs,
        theory: theory.name,
        text: &text,
    };
    let root = path.with_file_name(format!("<check {}>.dale", theory.name));
    let main = format!(
        "\\theory {CHECK_THEORY} {{ \\use std::{}::*; }}\n",
        theory.name
    );
    f(root, main, &fs)
}

/// The name of the theory that names a library theory when one is analyzed by itself.
const CHECK_THEORY: &str = "StdLibraryCheck";

/// Serves `text` as the text of the library theory `theory`.
struct Override<'a> {
    inner: &'a dyn FileSource,
    theory: &'static str,
    text: &'a str,
}

impl FileSource for Override<'_> {
    fn read(&self, path: &Path) -> std::io::Result<String> {
        self.inner.read(path)
    }

    fn std_text(&self, theory: &stdlib::StdTheory) -> String {
        if theory.name == self.theory {
            self.text.to_string()
        } else {
            self.inner.std_text(theory)
        }
    }
}

fn run(path: PathBuf, text: String, fs: &dyn FileSource) -> Analysis {
    let Loaded {
        sources,
        mut pcx,
        mut diagnostics,
        raw,
    } = load(path, text, fs);
    let mut analysis = Analysis {
        sources,
        diagnostics: Vec::new(),
        symbols: Vec::new(),
        references: Vec::new(),
    };
    let Some(raw) = raw else {
        analysis.diagnostics = diagnostics;
        return analysis;
    };
    let failed = diagnostics.iter().any(|d| d.severity == Severity::Error);

    let arena = DroplessArena::default();
    // As in `parse_text`, so that the symbols of the IR are the same.
    pcx.intern(super::SkolemNames::DELTA);
    pcx.intern(super::SkolemNames::DEFINITIONAL);
    let interner = pcx.interner;
    let files = analysis.sources.table();
    let cx = Ctx {
        ir_arena: &arena,
        interner: &interner,
        files: &files,
    };

    let resolver = resolve(cx, &raw);
    let mut indexer = Indexer {
        resolver: &resolver,
        interner: &interner,
        files: &files,
        sources: &analysis.sources,
        path: Vec::new(),
        owner: None,
        in_operators: false,
        symbols: Vec::new(),
        by_def: FxMap::default(),
        builtins: HashMap::new(),
        pending: Vec::new(),
    };
    indexer.visit_file(&raw);
    let (symbols, references) = indexer.finish();
    analysis.symbols = symbols;
    analysis.references = references;

    let resolved = resolver.errors.is_empty();
    for e in &resolver.errors {
        diagnostics.push(Diagnostic {
            severity: Severity::Error,
            phase: Phase::Resolve,
            message: e.format(cx),
            span: Some(files.span(*e.span())),
        });
    }
    // Lowering and checking need every name resolved (and a complete program).
    if resolved && !failed {
        let (map, unresolved) = ir::lower::lower(raw, cx, resolver);
        if unresolved.is_empty() {
            let spans = SpanIndex::build(&map);
            for e in check::check_ir(&map, &arena, &interner) {
                diagnostics.push(Diagnostic {
                    severity: if e.is_warning() {
                        Severity::Warning
                    } else {
                        Severity::Error
                    },
                    phase: Phase::Check,
                    message: e.format(),
                    span: spans.check_err_span(&e),
                });
            }
        } else {
            diagnostics.extend(unresolved.into_iter().map(|s| Diagnostic {
                severity: Severity::Error,
                phase: Phase::Lower,
                message: "No resolution found".to_string(),
                span: Some(s),
            }));
        }
    }
    analysis.diagnostics = diagnostics;
    analysis
}

// ----------------------------------------------------------------------------------------------
// Indexing
// ----------------------------------------------------------------------------------------------

/// The longest signature a hover shows, in lines.
const MAX_LINES: usize = 25;

struct Indexer<'a> {
    resolver: &'a Resolver,
    interner: &'a Interner<Symbol>,
    files: &'a FileTable,
    sources: &'a SourceMap,
    /// The modules and the theory being read.
    path: Vec<String>,
    /// The declaration being read, for its parameters and schema variables.
    owner: Option<String>,
    in_operators: bool,
    symbols: Vec<SymbolInfo>,
    by_def: FxMap<DefId, usize>,
    builtins: HashMap<String, usize>,
    /// Names and what they resolve to; mapped to symbols at the end, when all declarations
    /// are known.
    pending: Vec<(raw::Span, Res, bool)>,
}

impl Indexer<'_> {
    fn name(&self, s: Symbol) -> &str {
        self.interner.get(s)
    }

    fn span(&self, s: raw::Span) -> Span {
        self.files.span(s)
    }

    fn snippet(&self, s: raw::Span) -> String {
        self.sources.snippet(self.span(s)).to_string()
    }

    /// The snippet of a declaration, cut to [`MAX_LINES`].
    fn excerpt(&self, s: raw::Span) -> String {
        let text = self.snippet(s);
        let lines: Vec<&str> = text.lines().collect();
        if lines.len() <= MAX_LINES {
            return dedent(&text);
        }
        let mut cut = lines[..MAX_LINES].join("\n");
        cut.push_str("\n  ...");
        dedent(&cut)
    }

    /// The `//` lines right above the line of `s`.
    fn doc(&self, s: raw::Span) -> Option<String> {
        let span = self.span(s);
        let file = self.sources.file(span.file)?;
        let before = file.text.get(..span.start)?;
        let line_start = before.rfind('\n').map_or(0, |i| i + 1);
        let mut lines: Vec<&str> = before[..line_start]
            .lines()
            .rev()
            .map(str::trim)
            .take_while(|l| l.starts_with("//"))
            .map(|l| {
                let l = l.trim_start_matches('/');
                l.strip_prefix(' ').unwrap_or(l)
            })
            .collect();
        lines.reverse();
        (!lines.is_empty()).then(|| lines.join("\n"))
    }

    fn container(&self) -> Option<String> {
        self.owner.clone().or_else(|| {
            (!self.path.is_empty()).then(|| {
                let mut s = self.path.join("::");
                s.insert(0, '`');
                s.push('`');
                s
            })
        })
    }

    /// Records the declaration `id` named `name`.
    fn declare(
        &mut self,
        id: raw::NodeId,
        name: raw::Ident,
        kind: SymbolKind,
        decl: Option<raw::Span>,
        signature: String,
    ) {
        let Some(def) = self.resolver.try_def_id(id) else {
            return;
        };
        // Parameters and locals sit inside other declarations: a comment above is not theirs.
        let doc = match kind {
            SymbolKind::SortParam | SymbolKind::CostParam | SymbolKind::CostLocal => None,
            _ => self.doc(decl.unwrap_or(name.span)),
        };
        let info = SymbolInfo {
            name: self.name(name.node).to_string(),
            kind,
            def: Some(self.span(name.span)),
            decl: decl.map(|d| self.span(d)),
            container: self.container(),
            signature,
            doc,
        };
        self.by_def.insert(def, self.symbols.len());
        self.symbols.push(info);
        self.pending
            .push((name.span, Res::Def(ir::DefKind::File, def), true));
    }

    fn reference(&mut self, span: raw::Span, res: Option<Res>) {
        if let Some(r @ (Res::Def(..) | Res::Builtin(_))) = res {
            self.pending.push((span, r, false));
        }
    }

    fn builtin(&mut self, name: Symbol) -> Option<usize> {
        let name = self.name(name).to_string();
        if let Some(&i) = self.builtins.get(&name) {
            return Some(i);
        }
        let (kind, signature) = if let Some(b) = cost::builtin(&name) {
            let mut args: Vec<String> = b.params.iter().map(ty).collect();
            if let Some(r) = b.rest {
                args.push(format!("{}...", ty(&r)));
            }
            let sig = format!("{name}({}) -> {}", args.join(", "), ty(&b.ret));
            (SymbolKind::Builtin, format!("{sig}  // stage: {}", b.stage))
        } else if cost::is_guard(&name) {
            (SymbolKind::Guard, format!("guard {name};"))
        } else {
            return None;
        };
        let i = self.symbols.len();
        self.symbols.push(SymbolInfo {
            name: name.clone(),
            kind,
            def: None,
            decl: None,
            container: None,
            signature,
            doc: None,
        });
        self.builtins.insert(name, i);
        Some(i)
    }

    fn finish(mut self) -> (Vec<SymbolInfo>, Vec<Reference>) {
        let pending = std::mem::take(&mut self.pending);
        let mut refs: Vec<Reference> = pending
            .into_iter()
            .filter_map(|(span, res, is_def)| {
                let symbol = match res {
                    Res::Def(_, def) => *self.by_def.get(&def)?,
                    Res::Builtin(name) => self.builtin(name)?,
                    Res::Err => return None,
                };
                let span = self.span(span);
                (span.start < span.end).then_some(Reference {
                    span,
                    symbol,
                    is_def,
                })
            })
            .collect();
        refs.sort_by_key(|r| (r.span.file, r.span.start, r.span.end));
        refs.dedup_by_key(|r| (r.span.file, r.span.start, r.span.end));
        (self.symbols, refs)
    }

    fn with_owner(&mut self, owner: String, f: impl FnOnce(&mut Self)) {
        let old = self.owner.replace(owner);
        f(self);
        self.owner = old;
    }

    /// The names of a `\\use` tree: the modules and theory of its path, and the declaration a
    /// simple leaf imports. `id` identifies the leaf as for [`Resolver::try_import_res`].
    fn use_tree(&mut self, tree: &raw::UseTree, id: raw::NodeId) {
        let segs = &tree.prefix.segments;
        let leaf = matches!(tree.kind, raw::UseTreeKind::Simple(_));
        for (i, s) in segs.iter().enumerate() {
            if leaf && i + 1 == segs.len() {
                let imported = self.resolver.try_import_res(id).and_then(|r| {
                    [r.op_ns, r.sort_ns, r.rule_set_ns, r.cost_ns, r.rule_ns]
                        .into_iter()
                        .flatten()
                        .next()
                });
                self.reference(s.ident.span, imported);
                if let raw::UseTreeKind::Simple(Some(rename)) = tree.kind {
                    self.reference(rename.span, imported);
                }
            } else {
                self.reference(s.ident.span, self.resolver.get_res(s.id));
            }
        }
        if let raw::UseTreeKind::Nested { items, .. } = &tree.kind {
            for (t, nid) in items {
                self.use_tree(t, *nid);
            }
        }
    }

    fn generics(&self, params: &[raw::GenericParam]) -> String {
        if params.is_empty() {
            return String::new();
        }
        let names: Vec<&str> = params.iter().map(|p| self.name(p.name.node)).collect();
        format!("<{}>", names.join(", "))
    }

    /// `<S>{S: 0}(A, B)`: generics, binding and argument sorts of an operator.
    fn op_shape(
        &self,
        params: &[raw::GenericParam],
        bind: &Option<raw::BindSpec>,
        args: &[raw::Sort],
    ) -> String {
        let mut s = self.generics(params);
        if let Some(b) = bind {
            s.push_str(&self.snippet(b.span));
        }
        if !args.is_empty() || bind.is_some() {
            let args: Vec<String> = args.iter().map(|a| self.snippet(a.span)).collect();
            s.push_str(&format!("({})", args.join(", ")));
        }
        s
    }
}

fn ty(t: &Ty) -> String {
    format!("{t:?}")
}

/// Removes the indentation that all lines but the first share (the first starts at the span).
fn dedent(text: &str) -> String {
    let mut lines = text.lines();
    let Some(first) = lines.next() else {
        return String::new();
    };
    let rest: Vec<&str> = lines.collect();
    let indent = rest
        .iter()
        .filter(|l| !l.trim().is_empty())
        .map(|l| l.len() - l.trim_start().len())
        .min()
        .unwrap_or(0);
    // Keep the body indented relative to the first line.
    let indent = indent.saturating_sub(2);
    let mut out = first.to_string();
    for l in rest {
        out.push('\n');
        out.push_str(l.get(indent..).unwrap_or(l.trim_start()));
    }
    out
}

impl<'ast> Visit<'ast> for Indexer<'_> {
    fn visit_module(&mut self, x: &'ast raw::Module) {
        let name = self.name(x.name.node).to_string();
        if name == stdlib::STD && x.span.0 == x.span.1 {
            // The library module the loader adds: it has no declaration of its own.
            if let Some(def) = self.resolver.try_def_id(x.id) {
                self.by_def.insert(def, self.symbols.len());
                self.symbols.push(SymbolInfo {
                    name: name.clone(),
                    kind: SymbolKind::Module,
                    def: None,
                    decl: None,
                    container: None,
                    signature: "\\module std".to_string(),
                    doc: Some("The standard library.".to_string()),
                });
            }
        } else {
            let file = if x.external {
                x.items.first().map(|i| match i {
                    raw::ModuleItem::Theory(t) => self.span(t.name.span).file,
                    raw::ModuleItem::Module(m) => self.span(m.name.span).file,
                })
            } else {
                None
            };
            let signature = match file.and_then(|f| self.sources.file(f)) {
                Some(f) => format!("\\module {name}; // {}", f.path.display()),
                None => format!("\\module {name}"),
            };
            self.declare(x.id, x.name, SymbolKind::Module, Some(x.span), signature);
            if let Some(file) = file
                && let Some(s) = self.symbols.last_mut()
            {
                s.def = Some(Span {
                    file,
                    start: 0,
                    end: 0,
                });
            }
        }
        self.path.push(name);
        raw::visit_module(self, x);
        self.path.pop();
    }

    fn visit_theory(&mut self, x: &'ast raw::Theory) {
        let name = self.name(x.name.node).to_string();
        if !x.problem && name != CHECK_THEORY {
            let file = self.span(x.name.span).file;
            let mut signature = format!("\\theory {name}");
            if let Some(f) = self.sources.file(file) {
                signature.push_str(&format!(" // {}", f.path.display()));
            }
            self.declare(x.id, x.name, SymbolKind::Theory, None, signature);
        }
        self.path.push(name);
        raw::visit_theory(self, x);
        self.path.pop();
    }

    fn visit_item(&mut self, x: &'ast raw::Item) {
        match &x.kind {
            raw::ItemKind::Use(tree) => self.use_tree(tree, x.id),
            raw::ItemKind::Operators(_) => {
                self.in_operators = true;
                raw::visit_item(self, x);
                self.in_operators = false;
            }
            _ => raw::visit_item(self, x),
        }
    }

    fn visit_path_segment(&mut self, x: &'ast raw::PathSegment) {
        self.reference(x.ident.span, self.resolver.get_res(x.id));
    }

    fn visit_function_decl(&mut self, x: &'ast raw::FunctionDecl) {
        let m = &x.modifiers;
        let mut sig = String::new();
        for (on, kw) in [
            (m.rigid, "\\rigid "),
            (m.unique, "\\unique "),
            (m.skolem, "\\skolem "),
            (m.bound_var, "\\boundVar "),
            (m.subst, "\\subst "),
            (m.swap_bound, "\\swapBound "),
        ] {
            if on {
                sig.push_str(kw);
            }
        }
        if let Some(e) = m.eval {
            sig.push_str(&format!("\\eval({}) ", self.name(e.node)));
        }
        sig.push_str(self.name(x.name.node));
        sig.push_str(&self.op_shape(&x.params, &x.bind, &x.arg_sorts));
        sig.push_str(&format!(" -> {}", self.snippet(x.sort.span)));
        let kind = if self.in_operators {
            SymbolKind::Operator
        } else {
            SymbolKind::Function
        };
        self.declare(x.id, x.name, kind, None, sig);
        let owner = format!("{} `{}`", kind.describe(), self.name(x.name.node));
        self.with_owner(owner, |this| raw::visit_function_decl(this, x));
    }

    fn visit_predicate_decl(&mut self, x: &'ast raw::PredicateDecl) {
        let mut sig = String::new();
        if x.rigid {
            sig.push_str("\\rigid ");
        }
        if let Some(e) = x.eval {
            sig.push_str(&format!("\\eval({}) ", self.name(e.node)));
        }
        sig.push_str(self.name(x.name.node));
        sig.push_str(&self.op_shape(&x.params, &x.bind, &x.arg_sorts));
        self.declare(x.id, x.name, SymbolKind::Predicate, None, sig);
        let owner = format!("predicate `{}`", self.name(x.name.node));
        self.with_owner(owner, |this| raw::visit_predicate_decl(this, x));
    }

    fn visit_sort_decl(&mut self, x: &'ast raw::SortDecl) {
        let sig = self.excerpt(x.span).trim_end_matches(';').to_string();
        self.declare(x.id, x.name, SymbolKind::Sort, Some(x.span), sig);
        let owner = format!("sort `{}`", self.name(x.name.node));
        self.with_owner(owner, |this| raw::visit_sort_decl(this, x));
    }

    fn visit_generic_param(&mut self, x: &'ast raw::GenericParam) {
        let name = self.name(x.name.node).to_string();
        let sig = if self
            .owner
            .as_deref()
            .is_some_and(|o| o.starts_with("rule "))
        {
            format!("\\sortVar {name}")
        } else {
            name
        };
        self.declare(x.id, x.name, SymbolKind::SortParam, None, sig);
    }

    fn visit_rule(&mut self, x: &'ast raw::Rule) {
        let sig = self.excerpt(x.span);
        self.declare(x.id, x.name, SymbolKind::Rule, Some(x.span), sig);
        let owner = format!("rule `{}`", self.name(x.name.node));
        self.with_owner(owner, |this| raw::visit_rule(this, x));
    }

    fn visit_schema_var_decl(&mut self, x: &'ast raw::SchemaVarDecl) {
        let sig = self.excerpt(x.span).trim_end_matches(';').to_string();
        self.declare(x.id, x.name, SymbolKind::SchemaVar, Some(x.span), sig);
        raw::visit_schema_var_decl(self, x);
    }

    fn visit_rule_set_decl(&mut self, x: &'ast raw::RuleSetDecl) {
        let name = self.name(x.name.node).to_string();
        match &x.base {
            // `extend` / `override`: the name refers to the base ruleset.
            Some(base) => self.visit_path(base),
            None => {
                let sig = self.excerpt(x.span);
                self.declare(x.id, x.name, SymbolKind::RuleSet, Some(x.span), sig);
            }
        }
        self.with_owner(format!("ruleset `{name}`"), |this| {
            for p in &x.params {
                this.visit_cost_param(p);
            }
            for g in &x.guards {
                this.visit_guard(g);
            }
            for c in &x.computes {
                this.visit_expr(&c.var);
                for l in &c.loops {
                    this.visit_for_loop(l);
                }
                if let Some(cond) = &c.cond {
                    this.visit_expr(cond);
                }
                this.visit_expr(&c.value);
            }
            if let Some(i) = &x.instantiate {
                this.visit_expr(&i.var);
                this.visit_expr(&i.generator);
                this.visit_expr(&i.cost);
            }
            this.visit_expr(&x.body);
        });
    }

    fn visit_cost_item(&mut self, x: &'ast raw::CostItem) {
        let sig = self.excerpt(x.span);
        let (name, kind, owner) = match &x.kind {
            raw::CostItemKind::Const { name, .. } => (*name, SymbolKind::CostConst, "constant"),
            raw::CostItemKind::Fn { name, .. } => (*name, SymbolKind::CostFn, "cost function"),
        };
        self.declare(x.id, name, kind, Some(x.span), sig);
        let owner = format!("{owner} `{}`", self.name(name.node));
        self.with_owner(owner, |this| raw::visit_cost_item(this, x));
    }

    fn visit_cost_param(&mut self, x: &'ast raw::CostParam) {
        let sig = self.excerpt(x.span);
        self.declare(x.id, x.name, SymbolKind::CostParam, Some(x.span), sig);
        raw::visit_cost_param(self, x);
    }

    fn visit_option_decl(&mut self, x: &'ast raw::OptionDecl) {
        let sig = self.excerpt(x.span).trim_end_matches(';').to_string();
        self.declare(x.id, x.name, SymbolKind::Option, Some(x.span), sig);
        let owner = format!("option `{}`", self.name(x.name.node));
        self.with_owner(owner, |this| {
            for v in &x.values {
                let mut sig = this.name(v.name.node).to_string();
                if v.default {
                    sig = format!("\\default {sig}");
                }
                this.declare(v.id, v.name, SymbolKind::OptionValue, Some(v.span), sig);
            }
        });
    }

    fn visit_setting(&mut self, x: &'ast raw::Setting) {
        raw::visit_setting(self, x);
        self.reference(x.value.span, self.resolver.get_res(x.id));
    }

    fn visit_expr(&mut self, x: &'ast raw::Expr) {
        if let raw::ExprKind::Let(id, name, value, _) = &x.kind {
            let sig = format!(
                "let {} = {}",
                self.name(name.node),
                self.excerpt(value.span)
            );
            self.declare(*id, *name, SymbolKind::CostLocal, None, sig);
        }
        raw::visit_expr(self, x);
    }

    fn visit_binder(&mut self, x: &'ast raw::Binder) {
        let sig = format!(
            "{} in {}",
            self.name(x.var.node),
            self.excerpt(x.generator.span)
        );
        self.declare(x.id, x.var, SymbolKind::CostLocal, None, sig);
        raw::visit_binder(self, x);
    }

    fn visit_for_loop(&mut self, x: &'ast raw::ForLoop) {
        let sig = format!("for {}", self.excerpt(x.span));
        self.declare(x.id, x.var, SymbolKind::CostLocal, None, sig);
        raw::visit_for_loop(self, x);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::frontend::Disk;

    fn analysis(src: &str) -> Analysis {
        analyze(PathBuf::from("test.dale"), src.to_string(), &Disk)
    }

    /// The symbol at the first occurrence of `needle` (plus `skip` bytes) in the main file.
    fn at<'a>(a: &'a Analysis, src: &str, needle: &str, nth: usize) -> Option<&'a SymbolInfo> {
        let off = src.match_indices(needle).nth(nth)?.0;
        a.symbol_at(FileId::new(0), off)
    }

    use dale_index::Idx;

    const SRC: &str = r"\theory T {
  \use std::Prop::*;
  \sorts { S; }
  \functions { c -> S; }
  \predicates { p(S); }
  \costs {
    // the base
    const K: Cost = -15000;
    fn f(x: Cost) -> Cost { x + K }
  }
  \rulesets { alpha { let y = f(1); y + scale(2, 1.0) } }
  \rules { r { \schemaVar b: Formula; \find(and(b, p(c))) \replacewith(b) \rulesets(alpha) } }
}
";

    #[test]
    fn indexes_definitions_and_uses() {
        let a = analysis(SRC);
        assert!(a.diagnostics.is_empty(), "{:?}", a.diagnostics);
        let k = at(&a, SRC, "K }", 0).unwrap();
        assert_eq!(
            (SymbolKind::CostConst, "const K: Cost = -15000;"),
            (k.kind, k.signature.as_str())
        );
        assert_eq!(Some("the base"), k.doc.as_deref());
        assert_eq!("K", a.sources.snippet(k.def.unwrap()));
        assert_eq!(Some("`T`"), k.container.as_deref());

        let and = at(&a, SRC, "and(b", 0).unwrap();
        assert_eq!(SymbolKind::Operator, and.kind);
        assert_eq!("\\rigid and(Formula, Formula) -> Formula", and.signature);
        assert_eq!(Some("`std::Prop`"), and.container.as_deref());
        let (path, _) = a.sources.location(and.def.unwrap()).unwrap();
        assert!(path.ends_with("std/Prop.dale"), "{}", path.display());

        let b = at(&a, SRC, "b, p", 0).unwrap();
        assert_eq!(
            (SymbolKind::SchemaVar, "\\schemaVar b: Formula"),
            (b.kind, b.signature.as_str())
        );
        let formula = at(&a, SRC, "Formula;", 0).unwrap();
        assert_eq!(SymbolKind::Sort, formula.kind);
        assert_eq!("p(S)", at(&a, SRC, "p(c)", 0).unwrap().signature);
        assert_eq!("c -> S", at(&a, SRC, "c))", 0).unwrap().signature);
        assert_eq!(
            SymbolKind::RuleSet,
            at(&a, SRC, "alpha) }", 0).unwrap().kind
        );
        let y = at(&a, SRC, "y + scale", 0).unwrap();
        assert_eq!("let y = f(1)", y.signature);
        let scale = at(&a, SRC, "scale", 0).unwrap();
        assert_eq!(SymbolKind::Builtin, scale.kind);
        assert!(scale.signature.starts_with("scale("), "{}", scale.signature);
        let std = at(&a, SRC, "std", 0).unwrap();
        assert_eq!((SymbolKind::Module, None), (std.kind, std.def));
        assert_eq!(SymbolKind::Theory, at(&a, SRC, "Prop", 0).unwrap().kind);
        // Declarations refer to themselves.
        assert_eq!(SymbolKind::Rule, at(&a, SRC, "r {", 0).unwrap().kind);
        let x = at(&a, SRC, "x: Cost", 0).unwrap();
        assert_eq!(
            (SymbolKind::CostParam, "x: Cost"),
            (x.kind, x.signature.as_str())
        );
        // A name and the uses of it.
        let k_sym = a
            .reference_at(FileId::new(0), SRC.find("K }").unwrap())
            .unwrap()
            .symbol;
        assert_eq!(2, a.references_to(k_sym).count());
    }

    #[test]
    fn collects_errors_of_all_names() {
        let src = "\\theory T { \\sorts { S; } \\functions { c -> Nope; d -> S; e -> Nada; } }";
        let a = analysis(src);
        let errs: Vec<_> = a
            .errors()
            .map(|d| a.sources.snippet(d.span.unwrap()))
            .collect();
        assert_eq!(vec!["Nope", "Nada"], errs);
        // The rest is still indexed.
        assert_eq!(SymbolKind::Sort, at(&a, src, "S; e", 0).unwrap().kind);
    }

    #[test]
    fn parse_and_check_errors() {
        let a = analysis("\\theory T { \\sorts { S } }");
        let d = a.errors().next().unwrap();
        assert_eq!(Phase::Parse, d.phase);
        assert!(a.symbols.is_empty());

        let a = analysis(
            "\\theory T {\n  \\sorts {}\n  \\rulesets { a { if 1 { 0 } else { 1 } } }\n}\n",
        );
        let d = a.errors().next().unwrap();
        assert_eq!(Phase::Check, d.phase);
        assert_eq!("1", a.sources.snippet(d.span.unwrap()));
    }

    #[test]
    fn library_files_analyze_cleanly() {
        for t in stdlib::THEORIES {
            let a = analyze(PathBuf::from(t.path), t.text.to_string(), &Disk);
            assert!(a.diagnostics.is_empty(), "{}: {:?}", t.path, a.diagnostics);
            let file = a.file_id(Path::new(t.path)).unwrap();
            assert!(a.references.iter().any(|r| r.span.file == file));
        }
        // The text given for a library file is the one analyzed.
        let prop = stdlib::THEORIES.iter().find(|t| t.name == "Prop").unwrap();
        let a = analyze(
            PathBuf::from(prop.path),
            prop.text.replace("\\top Any;", "\\top Any"),
            &Disk,
        );
        let d = a.errors().next().unwrap();
        assert_eq!(Phase::Parse, d.phase);
        assert_eq!(a.file_id(Path::new(prop.path)), d.span.map(|s| s.file));
    }
}
