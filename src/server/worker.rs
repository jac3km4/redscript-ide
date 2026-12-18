use std::cell::RefCell;
use std::collections::{HashMap, VecDeque};
use std::fmt::Display;
use std::ops::Range;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::time::Instant;

use crossbeam_channel::{Receiver, Sender};
use lsp_server::{ErrorCode, RequestId, ResponseError};
use lsp_types as lsp;
use serde::Serialize;
use serde_json::Value;

use super::LanguageServer;
use super::context::{CodeLocation, Document, LspContext};
use crate::buffers::Buffer;
use crate::diagnostics::DiagnosticBatch;

/// A shared cancellation flag for a single in-flight request.
///
/// The protocol thread flips it when a `$/cancelRequest` arrives, and the
/// analysis worker observes it at cooperative checkpoints. Cancellation is
/// best-effort: work already inside upstream `redscript` cannot be interrupted,
/// but a cancelled request's result is discarded and never reaches the client.
#[derive(Debug, Clone, Default)]
pub struct CancelToken(Arc<AtomicBool>);

impl CancelToken {
    pub fn cancel(&self) {
        self.0.store(true, Ordering::SeqCst);
    }

    pub fn is_cancelled(&self) -> bool {
        self.0.load(Ordering::SeqCst)
    }
}

thread_local! {
    /// Cancellation token for the request the analysis worker is currently
    /// executing. It lives on the worker thread so query helpers in `ls.rs` can
    /// check cancellation without threading a parameter through every call.
    static CURRENT_CANCEL: RefCell<Option<CancelToken>> = const { RefCell::new(None) };
}

/// Installs `token` as the current worker cancellation token.
pub(crate) fn set_current_cancel(token: CancelToken) {
    CURRENT_CANCEL.with(|current| *current.borrow_mut() = Some(token));
}

/// Clears the current worker cancellation token.
pub(crate) fn clear_current_cancel() {
    CURRENT_CANCEL.with(|current| *current.borrow_mut() = None);
}

/// Whether the analysis worker's current request has been cancelled.
pub(crate) fn is_cancelled() -> bool {
    CURRENT_CANCEL.with(|current| {
        current
            .borrow()
            .as_ref()
            .is_some_and(CancelToken::is_cancelled)
    })
}

/// Owned snapshot of a document, sent to the analysis worker because the
/// protocol thread keeps exclusive ownership of [`Buffers`]. Cloning a
/// [`Buffer`] is cheap (a `ropey::Rope` is reference counted).
#[derive(Clone)]
pub struct OwnedDocument {
    pub(super) path: PathBuf,
    pub(super) buffer: Buffer,
}

impl OwnedDocument {
    fn path(&self) -> &Path {
        &self.path
    }

    fn as_doc(&self) -> Document<'_> {
        Document::new(self.path.clone(), &self.buffer)
    }
}

/// Owned snapshot of a document plus a byte offset, the worker-side equivalent
/// of [`CodeLocation`].
#[derive(Clone)]
pub struct OwnedCodeLocation {
    pub(super) doc: OwnedDocument,
    pub(super) pos: u32,
}

impl OwnedCodeLocation {
    fn as_loc(&self) -> CodeLocation<'_> {
        CodeLocation::new(self.doc.as_doc(), self.pos)
    }
}

/// A request routed to the analysis worker.
pub(super) enum WorkerRequest {
    Hover(OwnedCodeLocation),
    Completion(OwnedCodeLocation),
    GotoDefinition(OwnedCodeLocation),
    DocumentSymbols(OwnedDocument),
    WorkspaceSymbol(String),
    Formatting {
        doc: OwnedDocument,
        tab_size: u16,
    },
    CodeAction {
        path: PathBuf,
        span: Range<u32>,
        context: lsp::CodeActionContext,
    },
    CodeActionResolve(Box<lsp::CodeAction>),
    CompletionResolve(Box<lsp::CompletionItem>),
}

/// Commands sent from the protocol thread to the analysis worker. The worker
/// owns the [`LanguageServer`] exclusively, so every state change and query
/// travels through this channel in protocol order.
pub(super) enum WorkerCmd {
    DocumentsChanged {
        documents: Vec<(PathBuf, Option<Buffer>)>,
    },
    FilesChanged {
        roots_rev: u64,
        paths: Vec<PathBuf>,
    },
    ChangeWorkspaceFolders {
        roots_rev: u64,
        added: Vec<PathBuf>,
        removed: Vec<PathBuf>,
    },
    Check {
        state_rev: u64,
        diag_rev: u64,
        roots_rev: u64,
        path: PathBuf,
    },
    StartupDiagnostics {
        state_rev: u64,
        diag_rev: u64,
    },
    Request {
        id: RequestId,
        method: String,
        request: Box<WorkerRequest>,
        started: Instant,
        cancel: CancelToken,
    },
    /// Barrier used on shutdown so every command queued before it completes in
    /// order; the worker acknowledges once it is reached.
    Flush(Sender<()>),
}

/// Events sent from the analysis worker back to the protocol thread.
pub(super) enum WorkerEvent {
    Response {
        id: RequestId,
        method: String,
        started: Instant,
        result: Result<Value, ResponseError>,
    },
    Diagnostics {
        state_rev: u64,
        diag_rev: u64,
        is_startup: bool,
        /// `None` when computation was aborted before producing a batch, so the
        /// protocol thread can decide whether to retry.
        batch: Option<DiagnosticBatch>,
    },
    WatchRoots {
        roots_rev: u64,
        roots: Vec<PathBuf>,
    },
    Error(String),
}

pub(super) fn response_error(code: ErrorCode, message: impl Display) -> ResponseError {
    ResponseError {
        code: code as i32,
        message: message.to_string(),
        data: None,
    }
}

pub(super) fn invalid_params(error: impl Display) -> ResponseError {
    response_error(ErrorCode::InvalidParams, error)
}

pub(super) fn response_value<R: Serialize>(
    result: anyhow::Result<R>,
) -> Result<Value, ResponseError> {
    result
        .and_then(|value| Ok(serde_json::to_value(value)?))
        .map_err(|err| response_error(ErrorCode::InternalError, err))
}

/// Like [`response_value`], but serializes a shared response in place instead of
/// cloning it first.
pub(super) fn response_value_shared<R: Serialize>(
    result: anyhow::Result<Arc<R>>,
) -> Result<Value, ResponseError> {
    result
        .and_then(|value| Ok(serde_json::to_value(&*value)?))
        .map_err(|err| response_error(ErrorCode::InternalError, err))
}

/// Executes a worker request against the language server, adapting the raw
/// result to the client's negotiated presentation capabilities.
pub(super) fn execute_request(
    server: &mut dyn LanguageServer,
    request: WorkerRequest,
    context: &LspContext,
) -> Result<Value, ResponseError> {
    match request {
        WorkerRequest::Hover(loc) => {
            response_value(server.hover(loc.as_loc(), context).map(|hover| {
                hover.map(|mut hover| {
                    context.adapt_hover(&mut hover);
                    hover
                })
            }))
        }
        WorkerRequest::Completion(loc) => {
            response_value_shared(server.completion_for_client(loc.as_loc(), context))
        }
        WorkerRequest::GotoDefinition(loc) => {
            response_value(server.goto_definition(loc.as_loc(), context))
        }
        WorkerRequest::DocumentSymbols(doc) => {
            let uri = context.uri(doc.path()).map_err(invalid_params)?;
            response_value(
                server
                    .document_symbols(doc.as_doc(), context)
                    .map(|symbols| context.adapt_document_symbols(symbols, &uri)),
            )
        }
        WorkerRequest::WorkspaceSymbol(query) => {
            response_value(server.workspace_symbol(&query, context))
        }
        WorkerRequest::Formatting { doc, tab_size } => {
            response_value(server.format(doc.as_doc(), tab_size, context))
        }
        WorkerRequest::CodeAction {
            path,
            span,
            context: action_context,
        } => response_value(server.code_action(path, span, action_context, context)),
        WorkerRequest::CodeActionResolve(action) => {
            response_value(server.code_action_resolve(*action, context))
        }
        WorkerRequest::CompletionResolve(item) => {
            response_value(server.completion_resolve(*item, context))
        }
    }
}

/// Whether a command computes background diagnostics, which interactive
/// requests may run ahead of.
pub(super) fn is_background_diagnostics(cmd: &WorkerCmd) -> bool {
    matches!(
        cmd,
        WorkerCmd::StartupDiagnostics { .. } | WorkerCmd::Check { .. }
    )
}

/// Promotes the first queued interactive request ahead of the background
/// diagnostic commands in front of it.
///
/// Only requests are moved, and only past other background diagnostics or
/// already-cancelled requests. A state mutation or the `Flush` barrier keeps its
/// position relative to the diagnostics, so causal ordering and the shutdown
/// barrier are preserved.
pub(super) fn promote_request(queue: &mut VecDeque<WorkerCmd>) -> bool {
    if !queue.front().is_some_and(is_background_diagnostics) {
        return false;
    }
    let mut promoted = None;
    for (index, cmd) in queue.iter().enumerate().skip(1) {
        match cmd {
            cmd if is_background_diagnostics(cmd) => {}
            // The protocol thread already answered the cancellation.
            WorkerCmd::Request { cancel, .. } if cancel.is_cancelled() => {}
            WorkerCmd::Request { .. } => {
                promoted = Some(index);
                break;
            }
            _ => break,
        }
    }
    let Some(index) = promoted else {
        return false;
    };
    let cmd = queue.remove(index).expect("index came from the queue");
    queue.push_front(cmd);
    true
}

/// The analysis worker thread. It owns the language server exclusively and
/// processes commands in order, emitting results as [`WorkerEvent`]s.
pub(super) fn worker_main<'a>(
    mut server: Box<dyn LanguageServer + 'a>,
    context: LspContext,
    cmd_rx: Receiver<WorkerCmd>,
    event_tx: Sender<WorkerEvent>,
    latest_state_rev: Arc<AtomicU64>,
    latest_diag_rev: Arc<AtomicU64>,
    dynamic_watch_files: bool,
) {
    let publish_roots =
        |roots_rev: u64, server: &dyn LanguageServer, event_tx: &Sender<WorkerEvent>| {
            if dynamic_watch_files {
                event_tx
                    .send(WorkerEvent::WatchRoots {
                        roots_rev,
                        roots: server.watch_roots(),
                    })
                    .ok();
            }
        };

    let mut queue: VecDeque<WorkerCmd> = VecDeque::new();
    loop {
        if queue.is_empty() {
            match cmd_rx.recv() {
                Ok(cmd) => queue.push_back(cmd),
                Err(_) => break,
            }
        }
        // Pull in everything already queued so a request can be promoted and a
        // burst of edits coalesced before the next command runs.
        queue.extend(cmd_rx.try_iter());
        promote_request(&mut queue);
        let cmd = queue.pop_front().expect("the queue is non-empty");
        match cmd {
            WorkerCmd::DocumentsChanged { mut documents, .. } => {
                // The protocol thread coalesces edits already buffered in the
                // connection, but edits arriving while the worker is busy enqueue
                // separate commands. Merge them so a burst triggers one rebuild.
                // A cancelled request is dropped rather than splitting the burst.
                loop {
                    match queue.front() {
                        Some(WorkerCmd::DocumentsChanged { .. }) => {
                            let Some(WorkerCmd::DocumentsChanged {
                                documents: more, ..
                            }) = queue.pop_front()
                            else {
                                unreachable!("the front is a DocumentsChanged command");
                            };
                            documents.extend(more);
                        }
                        Some(WorkerCmd::Request { cancel, .. }) if cancel.is_cancelled() => {
                            queue.pop_front();
                        }
                        _ => break,
                    }
                }
                // Keep only the newest buffer for each path: a burst of edits to
                // one document would otherwise re-apply the same overlay for
                // every queued command before the single rebuild.
                let mut latest: HashMap<PathBuf, usize> = HashMap::new();
                let mut deduped: Vec<(PathBuf, Option<Buffer>)> =
                    Vec::with_capacity(documents.len());
                for (path, buffer) in documents {
                    match latest.entry(path) {
                        std::collections::hash_map::Entry::Occupied(slot) => {
                            deduped[*slot.get()].1 = buffer;
                        }
                        std::collections::hash_map::Entry::Vacant(slot) => {
                            let path = slot.key().clone();
                            slot.insert(deduped.len());
                            deduped.push((path, buffer));
                        }
                    }
                }
                let borrowed: Vec<(PathBuf, Option<&Buffer>)> = deduped
                    .iter()
                    .map(|(path, buffer)| (path.clone(), buffer.as_ref()))
                    .collect();
                if let Err(err) = server.documents_changed(&borrowed, &context) {
                    event_tx.send(WorkerEvent::Error(format!("{err:#}"))).ok();
                }
                // Overlays never change the watched roots, so unlike the other
                // state commands this one does not re-publish them.
            }
            WorkerCmd::FilesChanged {
                roots_rev, paths, ..
            } => {
                if let Err(err) = server.files_changed(paths, &context) {
                    event_tx.send(WorkerEvent::Error(format!("{err:#}"))).ok();
                }
                publish_roots(roots_rev, &*server, &event_tx);
            }
            WorkerCmd::ChangeWorkspaceFolders {
                roots_rev,
                added,
                removed,
                ..
            } => {
                if let Err(err) = server.change_workspace_folders(added, removed, &context) {
                    event_tx.send(WorkerEvent::Error(format!("{err:#}"))).ok();
                }
                publish_roots(roots_rev, &*server, &event_tx);
            }
            WorkerCmd::Check {
                state_rev,
                diag_rev,
                roots_rev,
                path,
            } => {
                // Abort only when a save has already superseded this check; a
                // plain edit in another file must still refresh this batch's
                // cached quick fixes.
                let stale = || latest_diag_rev.load(Ordering::Acquire) != diag_rev;
                let cancel = CancelToken::default();
                set_current_cancel(cancel);
                let result = server.check_cancellable(path, &context, &stale);
                clear_current_cancel();
                match result {
                    Ok(Some(batch)) => {
                        event_tx
                            .send(WorkerEvent::Diagnostics {
                                state_rev,
                                diag_rev,
                                is_startup: false,
                                batch: Some(batch),
                            })
                            .ok();
                    }
                    Ok(None) => {}
                    Err(err) => {
                        event_tx.send(WorkerEvent::Error(format!("{err:#}"))).ok();
                    }
                }
                publish_roots(roots_rev, &*server, &event_tx);
            }
            WorkerCmd::StartupDiagnostics {
                state_rev,
                diag_rev,
            } => {
                let stale = || {
                    latest_state_rev.load(Ordering::Acquire) != state_rev
                        || latest_diag_rev.load(Ordering::Acquire) != diag_rev
                };
                let cancel = CancelToken::default();
                set_current_cancel(cancel);
                let result = server.startup_diagnostics(&context, &stale);
                clear_current_cancel();
                match result {
                    // Report aborts too so the protocol thread can retry when a
                    // launch-time document open superseded this computation.
                    Ok(batch) => {
                        event_tx
                            .send(WorkerEvent::Diagnostics {
                                state_rev,
                                diag_rev,
                                is_startup: true,
                                batch,
                            })
                            .ok();
                    }
                    Err(err) => {
                        event_tx.send(WorkerEvent::Error(format!("{err:#}"))).ok();
                    }
                }
            }
            WorkerCmd::Request {
                id,
                method,
                request,
                started,
                cancel,
            } => {
                if cancel.is_cancelled() {
                    continue;
                }
                set_current_cancel(cancel.clone());
                let result = execute_request(&mut *server, *request, &context);
                clear_current_cancel();
                // A cancelled request already received its `RequestCancelled`
                // response from the protocol thread; drop the late result.
                if cancel.is_cancelled() {
                    continue;
                }
                event_tx
                    .send(WorkerEvent::Response {
                        id,
                        method,
                        started,
                        result,
                    })
                    .ok();
            }
            WorkerCmd::Flush(ack) => {
                ack.send(()).ok();
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use lsp_types::request::Request;

    use super::*;

    #[test]
    fn promote_request_moves_only_requests_past_background_diagnostics() {
        let request = || WorkerCmd::Request {
            id: RequestId::from("1".to_owned()),
            method: lsp::request::WorkspaceSymbolRequest::METHOD.to_owned(),
            request: Box::new(WorkerRequest::WorkspaceSymbol(String::new())),
            started: Instant::now(),
            cancel: CancelToken::default(),
        };
        let startup = || WorkerCmd::StartupDiagnostics {
            state_rev: 0,
            diag_rev: 0,
        };
        let check = || WorkerCmd::Check {
            state_rev: 0,
            diag_rev: 0,
            roots_rev: 0,
            path: PathBuf::from("C:/test.reds"),
        };
        let documents = || WorkerCmd::DocumentsChanged { documents: vec![] };

        // A request is promoted past the background diagnostics in front of it.
        let mut queue = VecDeque::from([startup(), check(), request()]);
        assert!(promote_request(&mut queue));
        assert!(matches!(queue.front(), Some(WorkerCmd::Request { .. })));

        // A state mutation keeps its position, so nothing is promoted past it.
        let mut queue = VecDeque::from([startup(), documents(), request()]);
        assert!(!promote_request(&mut queue));
        assert!(matches!(
            queue.front(),
            Some(WorkerCmd::StartupDiagnostics { .. })
        ));

        // The shutdown barrier is never crossed.
        let (ack, _rx) = crossbeam_channel::unbounded();
        let mut queue = VecDeque::from([startup(), WorkerCmd::Flush(ack), request()]);
        assert!(!promote_request(&mut queue));

        // Nothing to promote when no request is queued, or the head is not a
        // background diagnostic.
        assert!(!promote_request(&mut VecDeque::from([startup(), check()])));
        assert!(!promote_request(&mut VecDeque::from([
            request(),
            startup()
        ])));
    }
}
