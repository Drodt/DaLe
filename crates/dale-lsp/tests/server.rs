//! The server driven by protocol messages, as a client would.

use std::{fs, path::PathBuf, str::FromStr};

use dale_lsp::{
    Server,
    text::{LineIndex, path_to_uri},
};
use lsp_server::{Message, Notification, Request, RequestId};
use lsp_types::{
    Diagnostic, DiagnosticSeverity, GotoDefinitionResponse, Hover, HoverContents, Location,
    Position, PublishDiagnosticsParams, Uri,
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
    assert!(h.contains("*schema variable* in `rule `r``"), "{h}");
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
