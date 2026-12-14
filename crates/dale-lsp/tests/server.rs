//! The server driven by protocol messages, as a client would.

use std::{fs, path::PathBuf, str::FromStr};

use dale_lsp::{
    Server,
    text::{LineIndex, path_to_uri},
};
use lsp_server::{Message, Notification, Request, RequestId};
use lsp_types::{
    CodeLens, Diagnostic, DiagnosticSeverity, DocumentHighlight, DocumentHighlightKind,
    DocumentSymbol, GotoDefinitionResponse, Hover, HoverContents, Location, OneOf, Position,
    PublishDiagnosticsParams, Range, SymbolKind, TextEdit, Uri, WorkspaceEdit, WorkspaceSymbol,
};
use serde_json::{Value, json};

/// A directory of files, removed on drop.
struct TempDir(PathBuf);

impl TempDir {
    fn new(name: &str, files: &[(&str, &str)]) -> Self {
        let dir = std::env::temp_dir().join(format!("dale-lsp-{name}-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        for (f, text) in files {
            fs::write(dir.join(f), text).unwrap();
        }
        TempDir(dir)
    }

    fn uri(&self, name: &str) -> Uri {
        path_to_uri(&self.0.join(name)).unwrap()
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

struct Client {
    server: Server,
    next_id: i32,
    /// The last published diagnostics per URI.
    published: Vec<PublishDiagnosticsParams>,
}

impl Client {
    fn new() -> Self {
        Client {
            server: Server::new(),
            next_id: 0,
            published: Vec::new(),
        }
    }

    fn receive(&mut self, out: Vec<Message>) -> Option<Value> {
        let mut result = None;
        for m in out {
            match m {
                Message::Notification(n) => {
                    let p: PublishDiagnosticsParams = serde_json::from_value(n.params).unwrap();
                    self.published.retain(|q| q.uri != p.uri);
                    self.published.push(p);
                }
                Message::Response(r) => {
                    result = Some(r.response_result.expect("an answer"));
                }
                Message::Request(_) => panic!("unexpected request"),
            }
        }
        result
    }

    fn notify(&mut self, method: &str, params: Value) {
        let out = self.server.handle(Message::Notification(Notification::new(
            method.into(),
            params,
        )));
        self.receive(out);
        let out = self.server.flush();
        self.receive(out);
    }

    fn open(&mut self, uri: &Uri, text: &str) {
        self.notify(
            "textDocument/didOpen",
            json!({ "textDocument": { "uri": uri, "languageId": "dale", "version": 1, "text": text } }),
        );
    }

    fn change(&mut self, uri: &Uri, text: &str) {
        self.notify(
            "textDocument/didChange",
            json!({ "textDocument": { "uri": uri, "version": 2 }, "contentChanges": [{ "text": text }] }),
        );
    }

    fn request(&mut self, method: &str, params: Value) -> Value {
        self.next_id += 1;
        let req = Request::new(RequestId::from(self.next_id), method.into(), params);
        let out = self.server.handle(Message::Request(req));
        self.receive(out).unwrap_or(Value::Null)
    }

    /// A request that may be refused: the result or the error message.
    fn try_request(&mut self, method: &str, params: Value) -> Result<Value, String> {
        self.next_id += 1;
        let req = Request::new(RequestId::from(self.next_id), method.into(), params);
        let mut out = self.server.handle(Message::Request(req));
        let Some(Message::Response(r)) = out.pop() else {
            panic!("no answer")
        };
        self.receive(out);
        r.response_result.map_err(|e| e.message)
    }

    fn rename(&mut self, uri: &Uri, pos: Position, name: &str) -> Result<WorkspaceEdit, String> {
        let mut params = Self::at(uri, pos);
        params["newName"] = json!(name);
        let v = self.try_request("textDocument/rename", params)?;
        Ok(serde_json::from_value(v).unwrap())
    }

    fn prepare_rename(&mut self, uri: &Uri, pos: Position) -> Result<Value, String> {
        self.try_request("textDocument/prepareRename", Self::at(uri, pos))
    }

    fn document_symbols(&mut self, uri: &Uri) -> Vec<DocumentSymbol> {
        let v = self.request(
            "textDocument/documentSymbol",
            json!({ "textDocument": { "uri": uri } }),
        );
        serde_json::from_value(v).unwrap()
    }

    fn workspace_symbols(&mut self, query: &str) -> Vec<WorkspaceSymbol> {
        let v = self.request("workspace/symbol", json!({ "query": query }));
        serde_json::from_value(v).unwrap()
    }

    /// The code lenses of the document: line, title and the number of locations they show.
    fn code_lenses(&mut self, uri: &Uri) -> Vec<(u32, String, usize)> {
        let v = self.request(
            "textDocument/codeLens",
            json!({ "textDocument": { "uri": uri } }),
        );
        let lenses: Vec<CodeLens> = serde_json::from_value(v).unwrap();
        lenses
            .into_iter()
            .map(|l| {
                let c = l.command.unwrap();
                let n = match &c.arguments {
                    Some(args) => {
                        assert_eq!("dale.showReferences", c.command);
                        assert_eq!(json!(uri), args[0]);
                        args[2].as_array().unwrap().len()
                    }
                    None => 0,
                };
                (l.range.start.line, c.title, n)
            })
            .collect()
    }

    fn diagnostics(&self, uri: &Uri) -> Vec<Diagnostic> {
        self.published
            .iter()
            .find(|p| &p.uri == uri)
            .map(|p| p.diagnostics.clone())
            .unwrap_or_default()
    }

    fn at(uri: &Uri, pos: Position) -> Value {
        json!({ "textDocument": { "uri": uri }, "position": pos })
    }

    fn hover(&mut self, uri: &Uri, pos: Position) -> Option<String> {
        let v = self.request("textDocument/hover", Self::at(uri, pos));
        let h: Option<Hover> = serde_json::from_value(v).unwrap();
        h.map(|h| match h.contents {
            HoverContents::Markup(m) => m.value,
            other => panic!("{other:?}"),
        })
    }

    fn definition(&mut self, uri: &Uri, pos: Position) -> Option<Location> {
        let v = self.request("textDocument/definition", Self::at(uri, pos));
        match serde_json::from_value::<Option<GotoDefinitionResponse>>(v).unwrap()? {
            GotoDefinitionResponse::Scalar(l) => Some(l),
            other => panic!("{other:?}"),
        }
    }
}

/// The position of the `nth` occurrence of `needle` in `text`, plus `skip` bytes.
fn pos(text: &str, needle: &str, nth: usize, skip: usize) -> Position {
    let off = text.match_indices(needle).nth(nth).expect(needle).0 + skip;
    LineIndex::new(text).position(off)
}

const BASE: &str = r"\theory Base {
  \use std::Prop::*;
  \sorts { S; }
  // the constant
  \functions { c -> S; }
  \predicates { p(S); }
}
";

const ROOT: &str = r"\module Lib;
\theory Root {
  \use Lib::Base::*;
  \use std::Prop::*;
  \costs {
    const CLOSE: Cost = -15000;
  }
  \rulesets { closing { CLOSE } }
  \rules {
    r {
      \schemaVar b: Formula;
      \find(and(b, p(c)))
      \replacewith(b)
      \rulesets(closing)
    }
  }
}
";

fn fixture(name: &str) -> (TempDir, Uri, Uri) {
    let dir = TempDir::new(name, &[("Lib.dale", BASE), ("root.dale", ROOT)]);
    let root = dir.uri("root.dale");
    let lib = dir.uri("Lib.dale");
    (dir, root, lib)
}

#[test]
fn valid_files_have_no_diagnostics() {
    let (_dir, root, _) = fixture("valid");
    let mut c = Client::new();
    c.open(&root, ROOT);
    assert_eq!(Vec::<Diagnostic>::new(), c.diagnostics(&root));
}

#[test]
fn syntax_error() {
    let (_dir, root, _) = fixture("syntax");
    let mut c = Client::new();
    let text = ROOT.replace("const CLOSE: Cost = -15000;", "const CLOSE: Cost = ;");
    c.open(&root, &text);
    let d = c.diagnostics(&root);
    assert_eq!(1, d.len(), "{d:?}");
    assert_eq!(Some(DiagnosticSeverity::ERROR), d[0].severity);
    assert_eq!(pos(&text, "= ;", 0, 2), d[0].range.start);
    assert!(
        d[0].message.contains("unexpected token"),
        "{}",
        d[0].message
    );
}

#[test]
fn unresolved_names_are_all_reported() {
    let (_dir, root, _) = fixture("unresolved");
    let mut c = Client::new();
    let text = ROOT
        .replace("{ CLOSE }", "{ CLOSED }")
        .replace("\\replacewith(b)", "\\replacewith(q)");
    c.open(&root, &text);
    let d = c.diagnostics(&root);
    let starts: Vec<Position> = d.iter().map(|d| d.range.start).collect();
    assert_eq!(
        vec![pos(&text, "CLOSED", 0, 0), pos(&text, "(q)", 0, 1)],
        starts,
        "{d:?}"
    );
    assert!(d[0].message.contains("CLOSED"));
}

#[test]
fn sort_error() {
    let (_dir, root, _) = fixture("sort");
    let mut c = Client::new();
    // `c` is of sort `S`, `and` takes formulas.
    let text = ROOT.replace("and(b, p(c))", "and(b, c)");
    c.open(&root, &text);
    let d = c.diagnostics(&root);
    assert_eq!(1, d.len(), "{d:?}");
    assert_eq!(
        Some("check"),
        d[0].code.as_ref().map(|c| match c {
            lsp_types::NumberOrString::String(s) => s.as_str(),
            _ => "",
        })
    );
    let start = pos(&text, "and(b, c)", 0, 0);
    assert_eq!(start.line, d[0].range.start.line, "{d:?}");
}

#[test]
fn errors_in_loaded_files_are_shown_until_fixed_in_the_editor() {
    let (_dir, root, lib) = fixture("loaded");
    let mut c = Client::new();
    c.open(&root, ROOT);
    // An unsaved edit of the module file breaks the root.
    c.open(&lib, &BASE.replace("p(S)", "q(S)"));
    let d = c.diagnostics(&root);
    assert!(
        d.iter()
            .any(|d| d.message.contains("Failed to resolve symbol p")),
        "{d:?}"
    );
    c.change(&lib, BASE);
    assert_eq!(Vec::<Diagnostic>::new(), c.diagnostics(&root));
    assert_eq!(Vec::<Diagnostic>::new(), c.diagnostics(&lib));
    // Closing a broken document clears its diagnostics.
    c.change(&lib, "\\theory Base {");
    assert!(!c.diagnostics(&lib).is_empty());
    c.notify(
        "textDocument/didClose",
        json!({ "textDocument": { "uri": lib } }),
    );
    assert_eq!(Vec::<Diagnostic>::new(), c.diagnostics(&lib));
}

#[test]
fn definition_across_files_and_into_the_library() {
    let (_dir, root, lib) = fixture("definition");
    let mut c = Client::new();
    c.open(&root, ROOT);
    // `c` is declared in the module file.
    let l = c.definition(&root, pos(ROOT, "p(c)", 0, 2)).unwrap();
    assert_eq!(lib, l.uri);
    assert_eq!(pos(BASE, "c -> S", 0, 0), l.range.start);
    // `Lib` in a `\use` path: the module file.
    let l = c.definition(&root, pos(ROOT, "Lib::", 0, 1)).unwrap();
    assert_eq!((lib.clone(), Position::new(0, 0)), (l.uri, l.range.start));
    // `Base` in a `\use` path: the theory.
    let l = c.definition(&root, pos(ROOT, "Base::", 0, 0)).unwrap();
    assert_eq!(pos(BASE, "Base", 0, 0), l.range.start);
    // A local declaration.
    let l = c.definition(&root, pos(ROOT, "{ CLOSE }", 0, 3)).unwrap();
    assert_eq!(
        (root.clone(), pos(ROOT, "CLOSE:", 0, 0)),
        (l.uri, l.range.start)
    );
    // A schema variable.
    let l = c.definition(&root, pos(ROOT, "(b)", 0, 1)).unwrap();
    assert_eq!(pos(ROOT, "b: Formula", 0, 0), l.range.start);
    // `and` is in the library.
    let l = c.definition(&root, pos(ROOT, "and(", 0, 1)).unwrap();
    assert!(
        l.uri.as_str().ends_with("/std/Prop.dale"),
        "{}",
        l.uri.as_str()
    );
    // Nothing on a keyword.
    assert_eq!(None, c.definition(&root, pos(ROOT, "\\find", 0, 2)));
}

#[test]
fn hover_shows_kind_signature_and_value() {
    let (_dir, root, _) = fixture("hover");
    let mut c = Client::new();
    c.open(&root, ROOT);
    let h = c.hover(&root, pos(ROOT, "{ CLOSE }", 0, 2)).unwrap();
    assert!(h.contains("const CLOSE: Cost = -15000;"), "{h}");
    assert!(h.contains("*cost constant* in `Root`"), "{h}");
    let h = c.hover(&root, pos(ROOT, "and(", 0, 0)).unwrap();
    assert!(
        h.contains("\\rigid and(Formula, Formula) -> Formula"),
        "{h}"
    );
    assert!(h.contains("*operator* in `std::Prop`"), "{h}");
    let h = c.hover(&root, pos(ROOT, "(b)", 0, 1)).unwrap();
    assert!(h.contains("\\schemaVar b: Formula"), "{h}");
    assert!(h.contains("*schema variable* in rule `r`"), "{h}");
    let h = c.hover(&root, pos(ROOT, "p(c)", 0, 2)).unwrap();
    assert!(h.contains("c -> S"), "{h}");
    assert!(h.contains("the constant"), "{h}");
    assert_eq!(None, c.hover(&root, pos(ROOT, "\\rules", 0, 1)));
}

#[test]
fn references() {
    let (_dir, root, _) = fixture("references");
    let mut c = Client::new();
    c.open(&root, ROOT);
    let v = c.request(
        "textDocument/references",
        json!({
            "textDocument": { "uri": root }, "position": pos(ROOT, "b: Formula", 0, 0),
            "context": { "includeDeclaration": true }
        }),
    );
    let locs: Vec<Location> = serde_json::from_value(v).unwrap();
    assert_eq!(3, locs.len(), "{locs:?}");
}

#[test]
fn library_files_have_no_diagnostics() {
    let mut c = Client::new();
    for t in dale_syn::frontend::stdlib::THEORIES {
        let uri = path_to_uri(std::path::Path::new(t.path)).unwrap();
        let text = fs::read_to_string(t.path).unwrap();
        c.open(&uri, &text);
        assert_eq!(Vec::<Diagnostic>::new(), c.diagnostics(&uri), "{}", t.path);
    }
    // Hover inside a library file.
    let prop = dale_syn::frontend::stdlib::THEORIES
        .iter()
        .find(|t| t.name == "Prop")
        .unwrap();
    let uri = path_to_uri(std::path::Path::new(prop.path)).unwrap();
    let h = c.hover(&uri, pos(prop.text, "CLOSE", 0, 0)).unwrap();
    assert!(h.contains("const CLOSE: Cost = -15000;"), "{h}");
}

#[test]
fn unknown_requests_are_errors() {
    let mut s = Server::new();
    let req = Request::new(
        RequestId::from(1),
        "textDocument/frobnicate".into(),
        json!({}),
    );
    let out = s.handle(Message::Request(req));
    let Some(Message::Response(r)) = out.last() else {
        panic!("{out:?}")
    };
    assert!(r.response_result.is_err());
    let _ = Uri::from_str("file:///x").unwrap();
}

/// The edits of a rename per file, as (range, new text), sorted.
fn edits_of(edit: &WorkspaceEdit, uri: &Uri) -> Vec<TextEdit> {
    let mut e = edit
        .changes
        .as_ref()
        .and_then(|c| c.get(uri))
        .cloned()
        .unwrap_or_default();
    e.sort_by_key(|e| (e.range.start.line, e.range.start.character));
    e
}

/// The range of the `nth` occurrence of `needle` in `text`.
fn range_of(text: &str, needle: &str, nth: usize) -> Range {
    Range::new(
        pos(text, needle, nth, 0),
        pos(text, needle, nth, needle.len()),
    )
}

#[test]
fn rename_across_files() {
    let (_dir, root, lib) = fixture("rename");
    let mut c = Client::new();
    c.open(&root, ROOT);
    // `c` is declared in the module file, which is not open: the edits use the file on disk.
    let e = c.rename(&root, pos(ROOT, "p(c)", 0, 2), "k").unwrap();
    assert_eq!(2, e.changes.as_ref().unwrap().len(), "{e:?}");
    let in_lib = edits_of(&e, &lib);
    assert_eq!(1, in_lib.len());
    assert_eq!(range_of(BASE, "c", 2), in_lib[0].range); // "constant", "\functions", `c`
    assert_eq!("k", in_lib[0].new_text);
    assert_eq!(
        vec![range_of(ROOT, "c))", 0).start],
        edits_of(&e, &root)
            .iter()
            .map(|e| e.range.start)
            .collect::<Vec<_>>()
    );

    // From the module file, open with unsaved changes: the edits use the buffer, and also
    // cover the open file that loads it.
    let edited = BASE.replace("// the constant\n", "// the constant (edited)\n");
    c.open(&lib, &edited);
    let e = c.rename(&lib, pos(&edited, "c -> S", 0, 0), "k").unwrap();
    assert_eq!(
        range_of(&edited, "c -> S", 0).start,
        edits_of(&e, &lib)[0].range.start
    );
    assert_eq!(1, edits_of(&e, &root).len());

    // A theory in a qualified path: only its segment changes.
    let e = c
        .rename(&root, pos(ROOT, "Base::", 0, 1), "Basics")
        .unwrap();
    let in_root = edits_of(&e, &root);
    assert_eq!(1, in_root.len());
    assert_eq!(range_of(ROOT, "Base", 0), in_root[0].range);
    assert_eq!(range_of(&edited, "Base", 0), edits_of(&e, &lib)[0].range);

    // A local declaration and its uses.
    let e = c
        .rename(&root, pos(ROOT, "CLOSE:", 0, 0), "CLOSING")
        .unwrap();
    assert_eq!(2, edits_of(&e, &root).len());
    assert_eq!(None, e.changes.as_ref().unwrap().get(&lib));
}

#[test]
fn rename_aliases() {
    let text = ROOT
        .replace(
            "\\use Lib::Base::*;",
            "\\use Lib::Base::{S, p};\n  \\use Lib::Base::c as d;",
        )
        .replace("p(c)", "p(d)");
    let (_dir, root, lib) = fixture("alias");
    let mut c = Client::new();
    c.open(&root, &text);
    assert_eq!(Vec::<Diagnostic>::new(), c.diagnostics(&root));
    // Renaming the alias: the alias and its uses.
    let e = c.rename(&root, pos(&text, "p(d)", 0, 2), "e").unwrap();
    assert_eq!(
        vec![
            range_of(&text, "d;", 0).start,
            range_of(&text, "d))", 0).start
        ],
        edits_of(&e, &root)
            .iter()
            .map(|e| e.range.start)
            .collect::<Vec<_>>()
    );
    assert_eq!(None, e.changes.as_ref().unwrap().get(&lib));
    // Renaming the declaration: the declaration and the imported name, not the alias.
    let e = c.rename(&root, pos(&text, "c as d", 0, 0), "k").unwrap();
    assert_eq!(
        vec![range_of(&text, "c as d", 0).start],
        edits_of(&e, &root)
            .iter()
            .map(|e| e.range.start)
            .collect::<Vec<_>>()
    );
    assert_eq!(1, edits_of(&e, &lib).len());
}

#[test]
fn rename_refusals() {
    let (_dir, root, _) = fixture("rename-refused");
    let mut c = Client::new();
    c.open(&root, ROOT);
    let at = pos(ROOT, "{ CLOSE }", 0, 2);
    for bad in ["let", "in", "1x", "a-b", "_", "", "x y"] {
        let e = c.rename(&root, at, bad).unwrap_err();
        assert!(e.contains("is not a name"), "{bad}: {e}");
    }
    // The name and its range.
    let v = c.prepare_rename(&root, at).unwrap();
    assert_eq!(json!("CLOSE"), v["placeholder"]);
    assert_eq!(json!(range_of(ROOT, "CLOSE", 1)), v["range"]);
    // Library declarations are renamed in the library file only.
    let e = c
        .prepare_rename(&root, pos(ROOT, "and(", 0, 1))
        .unwrap_err();
    assert!(e.contains("standard library"), "{e}");
    let e = c
        .rename(&root, pos(ROOT, "and(", 0, 1), "both")
        .unwrap_err();
    assert!(e.contains("standard library"), "{e}");
    let e = c
        .prepare_rename(&root, pos(ROOT, "Prop", 0, 1))
        .unwrap_err();
    assert!(e.contains("its file"), "{e}");
    // A module file.
    let e = c
        .prepare_rename(&root, pos(ROOT, "Lib;", 0, 1))
        .unwrap_err();
    assert!(e.contains("module"), "{e}");
    // Keywords and blanks: nothing to rename.
    assert_eq!(
        Ok(Value::Null),
        c.prepare_rename(&root, pos(ROOT, "\\find", 0, 2))
    );
    assert_eq!(
        Ok(Value::Null),
        c.prepare_rename(&root, pos(ROOT, "-15000", 0, 2))
    );
}

#[test]
fn rename_in_a_library_file() {
    let prop = dale_syn::frontend::stdlib::THEORIES
        .iter()
        .find(|t| t.name == "Prop")
        .unwrap();
    let uri = path_to_uri(std::path::Path::new(prop.path)).unwrap();
    let text = fs::read_to_string(prop.path).unwrap();
    let mut c = Client::new();
    c.open(&uri, &text);
    let e = c.rename(&uri, pos(&text, "CLOSE", 0, 0), "CLOSED").unwrap();
    let edits = edits_of(&e, &uri);
    assert_eq!(
        text.matches("CLOSE").count() - text.matches("CLOSE_").count(),
        edits.len()
    );
    // Nothing for the made-up file that names the theory.
    assert_eq!(1, e.changes.unwrap().len());
}

#[test]
fn document_highlights() {
    let (_dir, root, _) = fixture("highlight");
    let mut c = Client::new();
    c.open(&root, ROOT);
    let v = c.request(
        "textDocument/documentHighlight",
        Client::at(&root, pos(ROOT, "(b)", 0, 1)),
    );
    let hs: Vec<DocumentHighlight> = serde_json::from_value(v).unwrap();
    let got: Vec<(Position, Option<DocumentHighlightKind>)> =
        hs.iter().map(|h| (h.range.start, h.kind)).collect();
    assert_eq!(
        vec![
            (
                pos(ROOT, "b: Formula", 0, 0),
                Some(DocumentHighlightKind::WRITE)
            ),
            (pos(ROOT, "b, p", 0, 0), Some(DocumentHighlightKind::READ)),
            (pos(ROOT, "(b)", 0, 1), Some(DocumentHighlightKind::READ)),
        ],
        got
    );
    // `and` is declared in the library: only its use here.
    let v = c.request(
        "textDocument/documentHighlight",
        Client::at(&root, pos(ROOT, "and(", 0, 1)),
    );
    let hs: Vec<DocumentHighlight> = serde_json::from_value(v).unwrap();
    assert_eq!(1, hs.len());
    assert_eq!(Some(DocumentHighlightKind::READ), hs[0].kind);
}

/// The tree of document symbols as `kind name [detail]` lines, indented by depth.
fn tree(symbols: &[DocumentSymbol], depth: usize, out: &mut Vec<String>) {
    for s in symbols {
        let mut line = format!("{}{:?} {}", "  ".repeat(depth), s.kind, s.name);
        if let Some(d) = &s.detail {
            line.push_str(&format!(" [{d}]"));
        }
        out.push(line);
        assert!(
            s.range.start <= s.selection_range.start && s.selection_range.end <= s.range.end,
            "{s:?}"
        );
        tree(s.children.as_deref().unwrap_or_default(), depth + 1, out);
    }
}

#[test]
fn document_symbols() {
    let (_dir, root, lib) = fixture("symbols");
    let mut c = Client::new();
    c.open(&root, ROOT);
    c.open(&lib, BASE);
    let syms = c.document_symbols(&root);
    let mut lines = Vec::new();
    tree(&syms, 0, &mut lines);
    assert_eq!(
        vec![
            "Module Lib",
            "Class Root",
            "  Namespace \\costs",
            "    Constant CLOSE [: Cost = -15000]",
            "  Namespace \\rulesets",
            "    Event closing",
            "  Namespace \\rules",
            "    Method r",
        ],
        lines
    );
    // Ranges: the theory from its keyword to its brace, selected by its name.
    let theory = &syms[1];
    assert_eq!(pos(ROOT, "\\theory", 0, 0), theory.range.start);
    assert_eq!(range_of(ROOT, "Root", 0), theory.selection_range);
    let rules = &theory.children.as_ref().unwrap()[2];
    let keyword = Range::new(pos(ROOT, "\\rules {", 0, 0), pos(ROOT, "\\rules {", 0, 6));
    assert_eq!(keyword, rules.selection_range);
    let r = &rules.children.as_ref().unwrap()[0];
    assert_eq!(range_of(ROOT, "r {", 0).start, r.range.start);
    assert_eq!(
        Range::new(pos(ROOT, "r {", 0, 0), pos(ROOT, "r {", 0, 1)),
        r.selection_range
    );

    let mut lines = Vec::new();
    tree(&c.document_symbols(&lib), 0, &mut lines);
    assert_eq!(
        vec![
            "Class Base",
            "  Namespace \\sorts",
            "    Struct S",
            "  Namespace \\functions",
            "    Function c [ -> S]",
            "  Namespace \\predicates",
            "    Function p [(S)]",
        ],
        lines
    );
    assert_eq!(SymbolKind::CLASS, c.document_symbols(&lib)[0].kind);
}

#[test]
fn document_symbols_of_a_problem() {
    let text = fs::read_to_string(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../dale-syn/examples/PropProblem.dale"
    ))
    .unwrap();
    let dir = TempDir::new("problem", &[("p.dale", &text)]);
    let uri = dir.uri("p.dale");
    let mut c = Client::new();
    c.open(&uri, &text);
    let mut lines = Vec::new();
    tree(&c.document_symbols(&uri), 0, &mut lines);
    assert_eq!(
        vec![
            "Class Atoms",
            "  Namespace \\predicates",
            "    Function p",
            "    Function q",
            "    Function r",
            "Object \\problem",
            "  Field sequent [p, imp(p, q), imp(q, r) ==> and(q, r)]",
        ],
        lines
    );
}

#[test]
fn workspace_symbols() {
    let (_dir, root, lib) = fixture("workspace");
    let mut c = Client::new();
    assert!(c.workspace_symbols("CLOSE").is_empty());
    c.open(&root, ROOT);
    let names = |syms: &[WorkspaceSymbol]| -> Vec<(String, Option<String>)> {
        syms.iter()
            .map(|s| (s.name.clone(), s.container_name.clone()))
            .collect()
    };
    let found = c.workspace_symbols("clos");
    // Prefixes first: the cost constant of `Root` and the one of the library, the ruleset.
    let got = names(&found);
    assert!(
        got.contains(&("CLOSE".into(), Some("Root".into()))),
        "{got:?}"
    );
    assert!(
        got.contains(&("closing".into(), Some("Root".into()))),
        "{got:?}"
    );
    assert!(
        got.contains(&("CLOSE".into(), Some("std::Prop".into()))),
        "{got:?}"
    );
    // Across files: the module file, the library.
    let found = c.workspace_symbols("and");
    assert_eq!(
        ("and".to_string(), Some("std::Prop".into())),
        names(&found)[0]
    );
    assert_eq!(SymbolKind::OPERATOR, found[0].kind);
    let OneOf::Left(l) = &found[0].location else {
        panic!()
    };
    assert!(l.uri.as_str().ends_with("/std/Prop.dale"));
    let found = c.workspace_symbols("c");
    let base_c = found
        .iter()
        .find(|s| s.name == "c")
        .expect("the function of the module file");
    assert_eq!(Some("Lib::Base".into()), base_c.container_name);
    let OneOf::Left(l) = &base_c.location else {
        panic!()
    };
    assert_eq!(lib, l.uri);
    // Subsequences; no locals, parameters or schema variables.
    assert!(
        names(&c.workspace_symbols("clsng")).contains(&("closing".into(), Some("Root".into())))
    );
    assert!(!c.workspace_symbols("b").iter().any(|s| s.name == "b"));
    // Declared once, even if several open files load it.
    c.open(&lib, BASE);
    let found = c.workspace_symbols("and");
    assert_eq!(1, found.iter().filter(|s| s.name == "and").count());
}

#[test]
fn code_lenses() {
    let (_dir, root, lib) = fixture("lens");
    let mut c = Client::new();
    c.open(&root, ROOT);
    let line = |needle: &str| pos(ROOT, needle, 0, 0).line;
    assert_eq!(
        vec![
            (line("Root"), "0 references".to_string(), 0),
            (line("CLOSE:"), "1 reference".to_string(), 1),
            (line("closing {"), "1 reference".to_string(), 1),
            (line("closing {"), "used by 1 rule".to_string(), 1),
            (line("r {"), "0 references".to_string(), 0),
        ],
        c.code_lenses(&root)
    );
    // In the module file: the uses in the open file that loads it count.
    c.open(&lib, BASE);
    let line = |needle: &str| pos(BASE, needle, 0, 0).line;
    assert_eq!(
        vec![
            (line("Base"), "1 reference".to_string(), 1),
            (line("S;"), "2 references".to_string(), 2),
            (line("c -> S"), "1 reference".to_string(), 1),
            (line("p(S)"), "1 reference".to_string(), 1),
        ],
        c.code_lenses(&lib)
    );
}

#[test]
fn rulesets_used_by_several_rules() {
    let text = ROOT.replace(
        "      \\rulesets(closing)\n    }\n",
        "      \\rulesets(closing)\n    }\n    r2 { \\find(true) \\closegoal \\rulesets(closing) }\n",
    );
    let (_dir, root, _) = fixture("lens2");
    let mut c = Client::new();
    c.open(&root, &text);
    assert_eq!(Vec::<Diagnostic>::new(), c.diagnostics(&root));
    let lenses = c.code_lenses(&root);
    assert!(
        lenses.contains(&(
            pos(&text, "closing {", 0, 0).line,
            "used by 2 rules".into(),
            2
        )),
        "{lenses:?}"
    );
}
