//! The state of the server and its answers to the messages of the client.
//!
//! Every open document is analyzed as a main file ([`dale_syn::analyze`]), with the open
//! documents in place of their files on disk (also for the files of `\module Name;` and the
//! theories of the standard library). After a change, all open documents are analyzed again, as
//! they may load each other; this happens once the client has no more messages queued, so a
//! burst of keystrokes costs one analysis.
//!
//! When a document is opened or saved, it is also lowered into a `dale-logic` signature and its
//! rules ([`dale_theory::Theory::diagnose`]), which finds errors the front end does not (in the
//! signature, the term order, the triggers, the problem) and the rules that cannot be loaded.
//! These diagnostics stay until the document changes. Lowering is not run on every keystroke as
//! it keeps (leaks) the parsed program, see [`dale_syn::Parsed`].

use std::{
    fs, io,
    path::{Path, PathBuf},
};

use dale_syn::{
    Analysis, FileSource, Reference, Severity, SymbolInfo, frontend::stdlib, ir::FileId,
};
use lsp_server::{ErrorCode, Message, Notification, Request, RequestId, Response};
use lsp_types::{
    CodeLensOptions, CodeLensParams, Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity,
    DidChangeTextDocumentParams, DidCloseTextDocumentParams, DidOpenTextDocumentParams,
    DidSaveTextDocumentParams, DocumentHighlightParams, DocumentSymbolParams,
    DocumentSymbolResponse, GotoDefinitionParams, GotoDefinitionResponse, Hover, HoverContents,
    HoverParams, HoverProviderCapability, Location, MarkupContent, MarkupKind, NumberOrString,
    OneOf, PublishDiagnosticsParams, Range, ReferenceParams, RenameOptions, RenameParams,
    SaveOptions, ServerCapabilities, TextDocumentPositionParams, TextDocumentSyncCapability,
    TextDocumentSyncKind, TextDocumentSyncOptions, TextDocumentSyncSaveOptions, Uri,
    WorkDoneProgressOptions, WorkspaceSymbolParams, WorkspaceSymbolResponse,
    notification::{
        DidChangeTextDocument, DidCloseTextDocument, DidOpenTextDocument, DidSaveTextDocument,
        Notification as _, PublishDiagnostics,
    },
    request::{
        CodeLensRequest, DocumentHighlightRequest, DocumentSymbolRequest, GotoDefinition,
        HoverRequest, PrepareRenameRequest, References, Rename, Request as _,
        WorkspaceSymbolRequest,
    },
};

use crate::text::{LineIndex, path_to_uri, uri_to_path};

mod features;

pub use features::{RESERVED, SHOW_REFERENCES, is_identifier};

/// What the server can do.
pub fn capabilities() -> ServerCapabilities {
    ServerCapabilities {
        text_document_sync: Some(TextDocumentSyncCapability::Options(
            TextDocumentSyncOptions {
                open_close: Some(true),
                change: Some(TextDocumentSyncKind::FULL),
                save: Some(TextDocumentSyncSaveOptions::SaveOptions(SaveOptions {
                    include_text: Some(false),
                })),
                ..Default::default()
            },
        )),
        hover_provider: Some(HoverProviderCapability::Simple(true)),
        definition_provider: Some(OneOf::Left(true)),
        references_provider: Some(OneOf::Left(true)),
        rename_provider: Some(OneOf::Right(RenameOptions {
            prepare_provider: Some(true),
            work_done_progress_options: WorkDoneProgressOptions::default(),
        })),
        document_highlight_provider: Some(OneOf::Left(true)),
        document_symbol_provider: Some(OneOf::Left(true)),
        workspace_symbol_provider: Some(OneOf::Left(true)),
        code_lens_provider: Some(CodeLensOptions {
            resolve_provider: Some(false),
        }),
        ..Default::default()
    }
}

struct Doc {
    uri: Uri,
    /// The file the document is (for an unsaved document, a made-up path).
    path: PathBuf,
    text: String,
    analysis: Option<Analysis>,
    /// Diagnostics of lowering, for the last saved text; empty after a change.
    lowering: Vec<(PathBuf, Diagnostic)>,
    /// Lowering is due (the document was opened or saved).
    lower: bool,
}

#[derive(Default)]
pub struct Server {
    docs: Vec<Doc>,
    /// Some document changed since the last analysis.
    stale: bool,
    /// Closed documents, whose diagnostics are to be cleared.
    closed: Vec<Uri>,
}

impl Server {
    pub fn new() -> Self {
        Self::default()
    }

    /// Handles a message of the client; returns the messages to send back. Notifications only
    /// update the state: [`flush`](Self::flush) analyzes and publishes.
    pub fn handle(&mut self, msg: Message) -> Vec<Message> {
        match msg {
            Message::Request(req) => {
                let mut out = self.flush();
                out.push(Message::Response(self.request(req)));
                out
            }
            Message::Notification(n) => {
                self.notification(n);
                Vec::new()
            }
            Message::Response(_) => Vec::new(),
        }
    }

    /// Analyzes what changed and returns the diagnostics to publish.
    pub fn flush(&mut self) -> Vec<Message> {
        let lower = self.docs.iter().any(|d| d.lower);
        if !self.stale && !lower {
            return Vec::new();
        }
        if self.stale {
            let analyses: Vec<Analysis> = self
                .docs
                .iter()
                .map(|d| self.analyze(&d.path, &d.text))
                .collect();
            for (d, a) in self.docs.iter_mut().zip(analyses) {
                d.analysis = Some(a);
            }
        }
        for i in 0..self.docs.len() {
            if std::mem::take(&mut self.docs[i].lower) {
                let lowering = self.lowering(&self.docs[i]);
                self.docs[i].lowering = lowering;
            }
        }
        self.stale = false;
        let closed = std::mem::take(&mut self.closed)
            .into_iter()
            .map(|uri| (uri, Vec::new()));
        let open = self
            .docs
            .iter()
            .map(|d| (d.uri.clone(), self.diagnostics(d)));
        closed
            .chain(open)
            .map(|(uri, diagnostics)| {
                notification::<PublishDiagnostics>(PublishDiagnosticsParams {
                    uri,
                    diagnostics,
                    version: None,
                })
            })
            .collect()
    }

    fn notification(&mut self, n: Notification) {
        match n.method.as_str() {
            DidOpenTextDocument::METHOD => {
                let Ok(p) = n.extract::<DidOpenTextDocumentParams>(DidOpenTextDocument::METHOD)
                else {
                    return;
                };
                let uri = p.text_document.uri;
                self.docs.retain(|d| d.uri != uri);
                let path = uri_to_path(&uri).unwrap_or_else(|| PathBuf::from(uri.as_str()));
                self.docs.push(Doc {
                    uri,
                    path,
                    text: p.text_document.text,
                    analysis: None,
                    lowering: Vec::new(),
                    lower: true,
                });
                self.stale = true;
            }
            DidChangeTextDocument::METHOD => {
                let Ok(p) = n.extract::<DidChangeTextDocumentParams>(DidChangeTextDocument::METHOD)
                else {
                    return;
                };
                let Some(doc) = self.docs.iter_mut().find(|d| d.uri == p.text_document.uri) else {
                    return;
                };
                // Full sync: the last change is the whole text.
                if let Some(c) = p.content_changes.into_iter().last() {
                    doc.text = c.text;
                    doc.lowering.clear();
                    doc.lower = false;
                    self.stale = true;
                }
            }
            DidSaveTextDocument::METHOD => {
                let Ok(p) = n.extract::<DidSaveTextDocumentParams>(DidSaveTextDocument::METHOD)
                else {
                    return;
                };
                if let Some(doc) = self.docs.iter_mut().find(|d| d.uri == p.text_document.uri) {
                    doc.lower = true;
                }
            }
            DidCloseTextDocument::METHOD => {
                let Ok(p) = n.extract::<DidCloseTextDocumentParams>(DidCloseTextDocument::METHOD)
                else {
                    return;
                };
                self.docs.retain(|d| d.uri != p.text_document.uri);
                self.closed.push(p.text_document.uri);
                self.stale = true;
            }
            _ => {}
        }
    }

    fn request(&mut self, req: Request) -> Response {
        let id = req.id.clone();
        let result =
            match req.method.as_str() {
                HoverRequest::METHOD => req
                    .extract::<HoverParams>(HoverRequest::METHOD)
                    .map(|(_, p)| to_value(self.hover(&p.text_document_position_params))),
                GotoDefinition::METHOD => req
                    .extract::<GotoDefinitionParams>(GotoDefinition::METHOD)
                    .map(|(_, p)| to_value(self.definition(&p.text_document_position_params))),
                References::METHOD => {
                    req.extract::<ReferenceParams>(References::METHOD)
                        .map(|(_, p)| {
                            to_value(self.references(
                                &p.text_document_position,
                                p.context.include_declaration,
                            ))
                        })
                }
                DocumentHighlightRequest::METHOD => req
                    .extract::<DocumentHighlightParams>(DocumentHighlightRequest::METHOD)
                    .map(|(_, p)| to_value(self.highlights(&p.text_document_position_params))),
                DocumentSymbolRequest::METHOD => req
                    .extract::<DocumentSymbolParams>(DocumentSymbolRequest::METHOD)
                    .map(|(_, p)| {
                        to_value(
                            self.document_symbols(&p.text_document.uri)
                                .map(DocumentSymbolResponse::Nested),
                        )
                    }),
                WorkspaceSymbolRequest::METHOD => req
                    .extract::<WorkspaceSymbolParams>(WorkspaceSymbolRequest::METHOD)
                    .map(|(_, p)| {
                        to_value(WorkspaceSymbolResponse::Nested(
                            self.workspace_symbols(&p.query),
                        ))
                    }),
                CodeLensRequest::METHOD => req
                    .extract::<CodeLensParams>(CodeLensRequest::METHOD)
                    .map(|(_, p)| to_value(self.code_lenses(&p.text_document.uri))),
                PrepareRenameRequest::METHOD => {
                    match req.extract::<TextDocumentPositionParams>(PrepareRenameRequest::METHOD) {
                        Ok((_, p)) => return answer(id, self.prepare_rename(&p)),
                        Err(e) => Err(e),
                    }
                }
                Rename::METHOD => match req.extract::<RenameParams>(Rename::METHOD) {
                    Ok((_, p)) => {
                        return answer(id, self.rename(&p.text_document_position, &p.new_name));
                    }
                    Err(e) => Err(e),
                },
                _ => return error(id, ErrorCode::MethodNotFound, "unknown request"),
            };
        match result {
            Ok(v) => Response::new_ok(id, v),
            Err(e) => error(id, ErrorCode::InvalidParams, &format!("{e:?}")),
        }
    }

    // ------------------------------------------------------------------------------------------
    // Analysis
    // ------------------------------------------------------------------------------------------

    fn analyze(&self, path: &Path, text: &str) -> Analysis {
        dale_syn::analyze(
            path.to_path_buf(),
            text.to_string(),
            &Overlay { docs: &self.docs },
        )
    }

    /// The diagnostics of lowering the document, if the front end accepts it.
    fn lowering(&self, doc: &Doc) -> Vec<(PathBuf, Diagnostic)> {
        if doc
            .analysis
            .as_ref()
            .is_none_or(|a| a.errors().next().is_some())
        {
            return Vec::new();
        }
        let overlay = Overlay { docs: &self.docs };
        let Ok(parsed) = dale_syn::parse_with(doc.path.clone(), doc.text.clone(), &overlay) else {
            return Vec::new();
        };
        let diagnosis = dale_theory::Theory::diagnose(&parsed);
        let errors = diagnosis
            .errors
            .iter()
            .map(|d| (d, DiagnosticSeverity::ERROR));
        let skipped = diagnosis
            .skipped
            .iter()
            .map(|d| (d, DiagnosticSeverity::WARNING));
        errors
            .chain(skipped)
            .filter_map(|(d, severity)| {
                let (path, range) = match d.span {
                    Some(s) => {
                        let file = parsed.sources.file(s.file)?;
                        let range = LineIndex::new(&file.text).range(s.start, s.end);
                        (file.path.clone(), range)
                    }
                    None => (doc.path.clone(), Range::default()),
                };
                let diag = Diagnostic {
                    range,
                    severity: Some(severity),
                    code: Some(NumberOrString::String("lower".into())),
                    source: Some("dale".into()),
                    message: d.message.clone(),
                    ..Default::default()
                };
                Some((path, diag))
            })
            .collect()
    }

    /// The diagnostics to publish for an open document: those in its file, and the errors in
    /// files it loads that are not open themselves (at the start of the document, with a link).
    fn diagnostics(&self, doc: &Doc) -> Vec<Diagnostic> {
        let mut out = Vec::new();
        let Some(a) = &doc.analysis else {
            return out;
        };
        let own = a.file_id(&doc.path);
        for d in &a.diagnostics {
            let severity = match d.severity {
                Severity::Error => DiagnosticSeverity::ERROR,
                Severity::Warning => DiagnosticSeverity::WARNING,
            };
            let mut diag = Diagnostic {
                range: Range::default(),
                severity: Some(severity),
                code: Some(NumberOrString::String(d.phase.to_string())),
                source: Some("dale".into()),
                message: d.message.clone(),
                ..Default::default()
            };
            match d.span {
                Some(s) if Some(s.file) == own => {
                    diag.range = self.range(a, s.file, s.start, s.end).unwrap_or_default();
                }
                Some(s) => {
                    let Some(file) = a.sources.file(s.file) else {
                        continue;
                    };
                    if d.severity != Severity::Error || self.is_open(&file.path) {
                        continue;
                    }
                    let range = LineIndex::new(&file.text).range(s.start, s.end);
                    diag.message = format!(
                        "in {}:{}:{}: {}",
                        file.path.display(),
                        range.start.line + 1,
                        range.start.character + 1,
                        d.message
                    );
                    if let Some(uri) = self.uri_of(&file.path) {
                        diag.related_information = Some(vec![DiagnosticRelatedInformation {
                            location: Location { uri, range },
                            message: d.message.clone(),
                        }]);
                    }
                }
                None => {}
            }
            out.push(diag);
        }
        for (path, d) in &doc.lowering {
            if same_file(path, &doc.path) {
                out.push(d.clone());
            } else if d.severity == Some(DiagnosticSeverity::ERROR) && !self.is_open(path) {
                let mut d = d.clone();
                d.message = format!("in {}: {}", path.display(), d.message);
                d.range = Range::default();
                out.push(d);
            }
        }
        out
    }

    // ------------------------------------------------------------------------------------------
    // Requests
    // ------------------------------------------------------------------------------------------

    /// The analysis of the document and the name at the position in it.
    fn lookup(&self, pos: &TextDocumentPositionParams) -> Option<(&Analysis, Reference)> {
        let doc = self.docs.iter().find(|d| d.uri == pos.text_document.uri)?;
        let a = doc.analysis.as_ref()?;
        let file = a.file_id(&doc.path)?;
        let offset = LineIndex::new(&doc.text).offset(pos.position);
        Some((a, *a.reference_at(file, offset)?))
    }

    pub fn hover(&self, pos: &TextDocumentPositionParams) -> Option<Hover> {
        let (a, r) = self.lookup(pos)?;
        Some(Hover {
            contents: HoverContents::Markup(MarkupContent {
                kind: MarkupKind::Markdown,
                value: hover_text(&a.symbols[r.symbol]),
            }),
            range: self.range(a, r.span.file, r.span.start, r.span.end),
        })
    }

    pub fn definition(&self, pos: &TextDocumentPositionParams) -> Option<GotoDefinitionResponse> {
        let (a, r) = self.lookup(pos)?;
        let def = a.symbols[r.symbol].def?;
        let loc = self.location(a, def)?;
        Some(GotoDefinitionResponse::Scalar(loc))
    }

    pub fn references(
        &self,
        pos: &TextDocumentPositionParams,
        include_declaration: bool,
    ) -> Option<Vec<Location>> {
        let (a, r) = self.lookup(pos)?;
        Some(
            a.references_to(r.symbol)
                .filter(|r| include_declaration || !r.is_def)
                .filter_map(|r| self.location(a, r.span))
                .collect(),
        )
    }

    // ------------------------------------------------------------------------------------------
    // Locations
    // ------------------------------------------------------------------------------------------

    fn range(&self, a: &Analysis, file: FileId, start: usize, end: usize) -> Option<Range> {
        let text = &a.sources.file(file)?.text;
        Some(LineIndex::new(text).range(start, end))
    }

    fn location(&self, a: &Analysis, span: dale_syn::ir::Span) -> Option<Location> {
        let file = a.sources.file(span.file)?;
        let range = LineIndex::new(&file.text).range(span.start, span.end);
        Some(Location {
            uri: self.uri_of(&file.path)?,
            range,
        })
    }

    /// The URI of a file: that of the open document, else a `file:` URI.
    fn uri_of(&self, path: &Path) -> Option<Uri> {
        if let Some(d) = self.docs.iter().find(|d| same_file(&d.path, path)) {
            return Some(d.uri.clone());
        }
        let abs = if path.is_absolute() {
            path.to_path_buf()
        } else {
            std::env::current_dir().ok()?.join(path)
        };
        path_to_uri(&abs)
    }

    fn is_open(&self, path: &Path) -> bool {
        self.docs.iter().any(|d| same_file(&d.path, path))
    }
}

/// Serves open documents in place of their files.
struct Overlay<'a> {
    docs: &'a [Doc],
}

impl Overlay<'_> {
    fn open(&self, path: &Path) -> Option<&str> {
        self.docs
            .iter()
            .find(|d| same_file(&d.path, path))
            .map(|d| d.text.as_str())
    }
}

impl FileSource for Overlay<'_> {
    fn read(&self, path: &Path) -> io::Result<String> {
        match self.open(path) {
            Some(t) => Ok(t.to_string()),
            None => fs::read_to_string(path),
        }
    }

    /// The open document, else the file in the source tree (which may be newer than the server),
    /// else the library compiled into the server.
    fn std_text(&self, theory: &stdlib::StdTheory) -> String {
        let path = Path::new(theory.path);
        self.open(path)
            .map(str::to_string)
            .or_else(|| fs::read_to_string(path).ok())
            .unwrap_or_else(|| theory.text.to_string())
    }
}

fn same_file(a: &Path, b: &Path) -> bool {
    a == b
        || match (fs::canonicalize(a), fs::canonicalize(b)) {
            (Ok(a), Ok(b)) => a == b,
            _ => false,
        }
}

/// The hover of a symbol: its declaration, what it is and where, and its comment.
pub fn hover_text(s: &SymbolInfo) -> String {
    let mut out = format!("```dale\n{}\n```\n", s.signature);
    match &s.container {
        Some(c) => out.push_str(&format!("*{}* in {c}\n", s.kind.describe())),
        None => out.push_str(&format!("*{}*\n", s.kind.describe())),
    }
    if let Some(doc) = &s.doc {
        out.push_str("\n---\n\n");
        out.push_str(doc);
        out.push('\n');
    }
    out
}

fn notification<N: lsp_types::notification::Notification>(params: N::Params) -> Message {
    Message::Notification(Notification::new(N::METHOD.to_string(), params))
}

fn to_value<T: serde::Serialize>(v: T) -> serde_json::Value {
    serde_json::to_value(v).unwrap_or(serde_json::Value::Null)
}

/// The answer to a request that may be refused (with a message for the user).
fn answer<T: serde::Serialize>(id: RequestId, result: Result<T, String>) -> Response {
    match result {
        Ok(v) => Response::new_ok(id, to_value(v)),
        Err(e) => error(id, ErrorCode::RequestFailed, &e),
    }
}

fn error(id: RequestId, code: ErrorCode, message: &str) -> Response {
    Response::new_err(id, code as i32, message.to_string())
}
