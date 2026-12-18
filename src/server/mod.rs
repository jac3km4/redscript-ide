use std::collections::HashMap;
use std::ops::Range;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Instant;

use anyhow::{Context, bail};
use crossbeam_channel::{Receiver, Sender};
use lsp_server::{Connection, ErrorCode, Message, RequestId, Response, ResponseError};
use lsp_types::notification::Notification;
use lsp_types::request::Request;
use lsp_types::{self as lsp};
use serde_json::{Value, json};

use crate::buffers::{Buffer, Buffers, ChangeError};
use crate::diagnostics::{DiagnosticBatch, DiagnosticTracker};

mod context;
mod uri;
mod worker;

pub(crate) use context::CompletionPresentation;
pub use context::{CodeLocation, Document, LspContext};
use uri::is_file_uri;
pub(crate) use uri::{path_from_uri, workspace_folder_paths};
pub use worker::CancelToken;
#[cfg(test)]
use worker::execute_request;
pub(crate) use worker::is_cancelled;
use worker::{
    OwnedCodeLocation, OwnedDocument, WorkerCmd, WorkerEvent, WorkerRequest, invalid_params,
    response_error, worker_main,
};
#[cfg(test)]
pub(crate) use worker::{clear_current_cancel, set_current_cancel};

pub struct LspServer<'a> {
    connection: Connection,
    server: Option<Box<dyn LanguageServer + 'a>>,
    buffers: Buffers,
    context: LspContext,
    dynamic_watch_files: bool,
    watched_roots: Vec<PathBuf>,
    shutdown: bool,
    /// Requests dispatched to the worker that have not yet produced a response,
    /// keyed by id so `$/cancelRequest` can find and flag them.
    in_flight: HashMap<RequestId, CancelToken>,
    /// Monotonic revision of the document/workspace state. Diagnostics computed
    /// for an older revision are rejected before they reach the client.
    state_rev: u64,
    /// Monotonic revision of the watch-root state, tracked separately from
    /// `state_rev`. Document edits bump `state_rev` without changing roots, so a
    /// `WatchRoots` result must be validated against this revision instead; a
    /// root-changing command only supersedes an earlier one when its own
    /// `WatchRoots` event arrives later.
    roots_rev: u64,
    /// Monotonic revision of save-triggered checks, independent of `state_rev`
    /// so back-to-back saves only publish the latest batch.
    diag_rev: u64,
    /// The most recent saved file whose check has not yet been published. A
    /// save check can be superseded by a non-edit state change (for example a
    /// `.redscript` or dependency watcher event) while it is in flight; unlike
    /// startup diagnostics it has no other trigger, so the protocol thread
    /// retries it at the current revision. Cleared on a successful publication
    /// and on any unsaved edit, which must keep the in-flight check rejected.
    pending_check: Option<PathBuf>,
    latest_state_rev: Arc<AtomicU64>,
    latest_diag_rev: Arc<AtomicU64>,
    /// Authoritative diagnostic publication state, owned by the protocol
    /// thread while the worker computes batches.
    diagnostics: DiagnosticTracker,
    /// Whether the initial workspace diagnostics still need to be computed.
    startup_pending: bool,
    /// Set once an edit or save supersedes the initial workspace diagnostics, so
    /// they are not recomputed after a launch-time document open.
    startup_edited: bool,
}

impl<'a> LspServer<'a> {
    fn new(
        connection: Connection,
        server: Box<dyn LanguageServer + 'a>,
        context: LspContext,
        buffers: Buffers,
        dynamic_watch_files: bool,
        startup_pending: bool,
    ) -> Self {
        Self {
            connection,
            server: Some(server),
            buffers,
            context,
            dynamic_watch_files,
            watched_roots: vec![],
            shutdown: false,
            in_flight: HashMap::new(),
            state_rev: 0,
            roots_rev: 0,
            diag_rev: 0,
            pending_check: None,
            latest_state_rev: Arc::new(AtomicU64::new(0)),
            latest_diag_rev: Arc::new(AtomicU64::new(0)),
            diagnostics: DiagnosticTracker::default(),
            startup_pending,
            startup_edited: false,
        }
    }
}

impl LspServer<'_> {
    pub fn spawn<P>(
        prepare_init: impl Fn(Options, &LspContext) -> anyhow::Result<P>,
        create_server: impl for<'a> Fn(
            &'a P,
            &LspContext,
        ) -> anyhow::Result<Box<dyn LanguageServer + 'a>>,
    ) -> anyhow::Result<()> {
        let (connection, _io) = Connection::stdio();
        let mut context = LspContext::new(connection.sender.clone());
        let (id, params) = connection.initialize_start()?;

        let init_params: lsp::InitializeParams = serde_json::from_value(params)?;
        context.set_diagnostic_capabilities(&init_params.capabilities);
        context.set_code_action_capabilities(&init_params.capabilities);
        context.set_presentation_capabilities(&init_params.capabilities);
        log_initialization(&context, &init_params);
        let dynamic_watch_files = init_params
            .capabilities
            .workspace
            .as_ref()
            .and_then(|workspace| workspace.did_change_watched_files.as_ref())
            .and_then(|watch| watch.dynamic_registration)
            .unwrap_or(false);
        let workspace_folders =
            workspace_folder_paths(init_params.workspace_folders.unwrap_or_default(), &context)?;
        let options = Options::new(workspace_folders, init_params.initialization_options);
        let init_state = prepare_init(options, &context).inspect_err(|err| {
            context
                .logger()
                .error(format!("Initialization options failed: {err:#}"));
        })?;

        let server_capabilities = capabilities();
        let initialize_data = json!({
            "capabilities": server_capabilities,
            "serverInfo": {
                "name": env!("CARGO_PKG_NAME"),
                "version": env!("CARGO_PKG_VERSION")
            }
        });
        connection.initialize_finish(id, initialize_data)?;

        let server = create_server(&init_state, &context).inspect_err(|err| {
            let message = format!("Language server startup failed: {err:#}");
            context.logger().error(&message);
            context.show_message(lsp::MessageType::ERROR, message);
        })?;
        let mut this = LspServer::new(
            connection,
            server,
            context,
            Buffers::default(),
            dynamic_watch_files,
            true,
        );
        this.update_watchers()?;
        this.run()
    }

    /// Builds a protocol server over an in-memory connection with a caller
    /// supplied language server, so tests can drive the real protocol loop and
    /// worker thread against actual analysis.
    #[cfg(test)]
    pub(crate) fn for_test(
        server: Box<dyn LanguageServer + 'static>,
        buffers: Buffers,
        dynamic_watch_files: bool,
    ) -> (LspServer<'static>, Connection) {
        let (connection, client) = Connection::memory();
        let context = LspContext::new(connection.sender.clone());
        (
            LspServer::new(
                connection,
                server,
                context,
                buffers,
                dynamic_watch_files,
                false,
            ),
            client,
        )
    }

    fn run(&mut self) -> anyhow::Result<()> {
        let (cmd_tx, cmd_rx) = crossbeam_channel::unbounded::<WorkerCmd>();
        let (event_tx, event_rx) = crossbeam_channel::unbounded::<WorkerEvent>();
        // The worker owns the real server; the protocol thread only forwards work.
        let server = self.server.take().context("server already running")?;
        let context = self.context.clone();
        let latest_state_rev = self.latest_state_rev.clone();
        let latest_diag_rev = self.latest_diag_rev.clone();
        let dynamic_watch_files = self.dynamic_watch_files;

        std::thread::scope(|scope| {
            scope.spawn(move || {
                worker_main(
                    server,
                    context,
                    cmd_rx,
                    event_tx,
                    latest_state_rev,
                    latest_diag_rev,
                    dynamic_watch_files,
                );
            });
            self.protocol_loop(cmd_tx, event_rx)
        })
    }

    /// Protocol thread: never blocks on analysis. It reads client messages and
    /// worker events, forwards work to the worker, and rejects results computed
    /// for a state that has since been superseded.
    fn protocol_loop(
        &mut self,
        cmd_tx: Sender<WorkerCmd>,
        event_rx: Receiver<WorkerEvent>,
    ) -> anyhow::Result<()> {
        let connection_rx = self.connection.receiver.clone();
        let mut next_message: Option<Message> = None;

        if self.startup_pending {
            cmd_tx
                .send(WorkerCmd::StartupDiagnostics {
                    state_rev: 0,
                    diag_rev: 0,
                })
                .ok();
        }

        loop {
            let message = if let Some(message) = next_message.take() {
                message
            } else {
                enum Incoming {
                    Message(Message),
                    Event(WorkerEvent),
                    Disconnected,
                }
                let incoming = crossbeam_channel::select! {
                    recv(connection_rx) -> message => match message {
                        Ok(message) => Incoming::Message(message),
                        Err(_) => Incoming::Disconnected,
                    },
                    recv(event_rx) -> event => match event {
                        Ok(event) => Incoming::Event(event),
                        Err(_) => Incoming::Disconnected,
                    },
                };
                match incoming {
                    Incoming::Message(message) => message,
                    Incoming::Event(event) => {
                        self.handle_worker_event(event, Some(&cmd_tx))?;
                        continue;
                    }
                    // The client went away: returning drops `cmd_tx`, so the
                    // worker finishes its queue and exits before the scope joins.
                    Incoming::Disconnected => return Ok(()),
                }
            };

            match message {
                Message::Request(request) => {
                    if self.handle_protocol_request(request, &cmd_tx, &event_rx)? {
                        return Ok(());
                    }
                }
                Message::Notification(notif) => {
                    if self.handle_protocol_notification(
                        notif,
                        &cmd_tx,
                        &connection_rx,
                        &mut next_message,
                    )? {
                        return Ok(());
                    }
                }
                Message::Response(response) => self.handle_watcher_response(response),
            }
        }
    }

    fn handle_protocol_request(
        &mut self,
        request: lsp_server::Request,
        cmd_tx: &Sender<WorkerCmd>,
        event_rx: &Receiver<WorkerEvent>,
    ) -> anyhow::Result<bool> {
        if self.shutdown {
            // Answer `InvalidRequest` without touching the worker, keeping the
            // same request metadata log the active path emits.
            log_request_metadata(&self.context, &request);
            let error = response_error(ErrorCode::InvalidRequest, "Server is shut down");
            self.context.logger().error(format!(
                "Request failed method={} id={} code={} message={} elapsed_ms={:.3}",
                request.method, request.id, error.code, error.message, 0.0,
            ));
            self.connection.sender.send(Message::Response(Response {
                id: request.id,
                response_result: Err(error),
            }))?;
            return Ok(false);
        }
        if request.method == lsp::request::Shutdown::METHOD {
            // Validate params before acknowledging, so a malformed shutdown
            // still reports `InvalidParams`.
            if let Err(error) = serde_json::from_value::<()>(request.params) {
                let error = invalid_params(error);
                self.context.logger().error(format!(
                    "Request failed method={} id={} code={} message={} elapsed_ms={:.3}",
                    request.method, request.id, error.code, error.message, 0.0,
                ));
                self.connection.sender.send(Message::Response(Response {
                    id: request.id,
                    response_result: Err(error),
                }))?;
                return Ok(false);
            }
            // Barrier: every command queued before the flush completes in order
            // before shutdown is acknowledged.
            let (ack_tx, ack_rx) = crossbeam_channel::bounded(1);
            cmd_tx.send(WorkerCmd::Flush(ack_tx)).ok();
            loop {
                crossbeam_channel::select! {
                    recv(ack_rx) -> ack => {
                        if ack.is_ok() {
                            // The worker emitted every prior event before
                            // acknowledging, so drain them before returning.
                            while let Ok(event) = event_rx.try_recv() {
                                self.handle_worker_event(event, None)?;
                            }
                        }
                        break;
                    }
                    recv(event_rx) -> event => match event {
                        Ok(event) => self.handle_worker_event(event, None)?,
                        Err(_) => break,
                    },
                }
            }
            self.shutdown = true;
            self.connection.sender.send(Message::Response(Response {
                id: request.id,
                response_result: Ok(Value::Null),
            }))?;
            return Ok(false);
        }

        log_request_metadata(&self.context, &request);
        match self.parse_worker_request(&request.method, request.params) {
            Ok(worker_request) => {
                let cancel = CancelToken::default();
                self.in_flight.insert(request.id.clone(), cancel.clone());
                cmd_tx
                    .send(WorkerCmd::Request {
                        id: request.id,
                        method: request.method,
                        request: Box::new(worker_request),
                        started: Instant::now(),
                        cancel,
                    })
                    .ok();
            }
            Err(error) => {
                self.context.logger().error(format!(
                    "Request failed method={} id={} code={} message={} elapsed_ms={:.3}",
                    request.method, request.id, error.code, error.message, 0.0,
                ));
                self.connection.sender.send(Message::Response(Response {
                    id: request.id,
                    response_result: Err(error),
                }))?;
            }
        }
        Ok(false)
    }

    fn handle_protocol_notification(
        &mut self,
        notif: lsp_server::Notification,
        cmd_tx: &Sender<WorkerCmd>,
        connection_rx: &Receiver<Message>,
        next_message: &mut Option<Message>,
    ) -> anyhow::Result<bool> {
        if self.shutdown {
            // Once shut down, only `exit` matters.
            return Ok(notif.method == lsp::notification::Exit::METHOD);
        }
        match notif.method.as_str() {
            lsp::notification::Exit::METHOD => bail!("Received exit before shutdown"),
            lsp::notification::Initialized::METHOD => {}
            lsp::notification::DidChangeTextDocument::METHOD => {
                let mut pending: Vec<lsp::Uri> = Vec::new();
                let mut message = Message::Notification(notif);
                loop {
                    let Message::Notification(notif) = message else {
                        unreachable!();
                    };
                    match self.apply_document_change(notif.params) {
                        Ok(Some(uri)) if !pending.contains(&uri) => pending.push(uri),
                        Ok(_) => {}
                        Err(err) => self.context.logger().error(err),
                    }
                    // Only drain changes already queued; every other message is a barrier.
                    match connection_rx.try_recv() {
                        Ok(Message::Notification(notif))
                            if notif.method == lsp::notification::DidChangeTextDocument::METHOD =>
                        {
                            message = Message::Notification(notif);
                        }
                        other => {
                            *next_message = other.ok();
                            break;
                        }
                    }
                }
                if !pending.is_empty() {
                    self.state_rev += 1;
                    self.latest_state_rev
                        .store(self.state_rev, Ordering::Release);
                    self.startup_edited = true;
                    // An unsaved edit supersedes any pending save check: the
                    // resulting batch must stay rejected until the next save.
                    self.pending_check = None;
                    let documents = self.owned_documents(&pending);
                    cmd_tx.send(WorkerCmd::DocumentsChanged { documents }).ok();
                }
            }
            lsp::notification::DidOpenTextDocument::METHOD => {
                let lsp::DidOpenTextDocumentParams { text_document: doc } =
                    serde_json::from_value(notif.params)?;
                let uri = doc.uri;
                if !is_file_uri(&uri) {
                    self.context.logger().verbose(|| {
                        format!(
                            "Document open ignored (non-file URI) uri={} version={}",
                            uri.as_str(),
                            doc.version,
                        )
                    });
                    return Ok(false);
                }
                let path = path_from_uri(&uri)?;
                self.buffers.open(uri.clone(), doc.text, doc.version);
                self.state_rev += 1;
                self.latest_state_rev
                    .store(self.state_rev, Ordering::Release);
                let documents = vec![(path, self.buffers.get(&uri).cloned())];
                cmd_tx.send(WorkerCmd::DocumentsChanged { documents }).ok();
                // Emit after the state is committed: clients and tests use this
                // log as the point where the open has superseded pending work.
                self.context.logger().verbose(|| {
                    format!("Document open uri={} version={}", uri.as_str(), doc.version,)
                });
            }
            lsp::notification::DidCloseTextDocument::METHOD => {
                let lsp::DidCloseTextDocumentParams { text_document: doc } =
                    serde_json::from_value(notif.params)?;
                if !is_file_uri(&doc.uri) {
                    self.context.logger().verbose(|| {
                        format!(
                            "Document close ignored (non-file URI) uri={}",
                            doc.uri.as_str(),
                        )
                    });
                    return Ok(false);
                }
                let path = path_from_uri(&doc.uri)?;
                let version = self.buffers.get(&doc.uri).and_then(Buffer::version);
                self.buffers.remove(&doc.uri);
                self.state_rev += 1;
                self.latest_state_rev
                    .store(self.state_rev, Ordering::Release);
                cmd_tx
                    .send(WorkerCmd::DocumentsChanged {
                        documents: vec![(path, None)],
                    })
                    .ok();
                // Emit after the state is committed so the log marks the point
                // where the close has superseded pending work.
                self.context.logger().verbose(|| {
                    format!(
                        "Document close uri={} version={:?}",
                        doc.uri.as_str(),
                        version,
                    )
                });
            }
            lsp::notification::DidSaveTextDocument::METHOD => {
                let lsp::DidSaveTextDocumentParams {
                    text_document: doc,
                    text,
                } = serde_json::from_value(notif.params)?;
                if !is_file_uri(&doc.uri) {
                    self.context.logger().verbose(|| {
                        format!(
                            "Document save ignored (non-file URI) uri={}",
                            doc.uri.as_str(),
                        )
                    });
                    return Ok(false);
                }
                // Resolve the path before advancing revisions so a malformed
                // URI cannot request a check that is never queued.
                let path = path_from_uri(&doc.uri)?;
                // A save makes the on-disk content authoritative. Reload a
                // buffer left desynced by a rejected change so diagnostics and
                // queries stop using stale text.
                self.resync_desynced_buffer(&doc.uri, &path, text, cmd_tx);
                let version = self.buffers.get(&doc.uri).and_then(Buffer::version);
                self.diag_rev += 1;
                self.latest_diag_rev.store(self.diag_rev, Ordering::Release);
                self.startup_edited = true;
                self.pending_check = Some(path.clone());
                self.roots_rev += 1;
                cmd_tx
                    .send(WorkerCmd::Check {
                        state_rev: self.state_rev,
                        diag_rev: self.diag_rev,
                        roots_rev: self.roots_rev,
                        path,
                    })
                    .ok();
                // Emit after the revision is committed so the log marks the
                // point where the save has superseded pending work.
                self.context.logger().verbose(|| {
                    format!(
                        "Document save uri={} version={:?}",
                        doc.uri.as_str(),
                        version,
                    )
                });
            }
            lsp::notification::DidChangeWatchedFiles::METHOD => {
                let params: lsp::DidChangeWatchedFilesParams =
                    serde_json::from_value(notif.params)?;
                let paths = params
                    .changes
                    .into_iter()
                    .filter(|event| is_file_uri(&event.uri))
                    .filter(|event| !self.is_redundant_watcher_event(event))
                    .map(|event| path_from_uri(&event.uri))
                    .collect::<anyhow::Result<Vec<_>>>()?;
                if !paths.is_empty() {
                    self.state_rev += 1;
                    self.roots_rev += 1;
                    self.latest_state_rev
                        .store(self.state_rev, Ordering::Release);
                    cmd_tx
                        .send(WorkerCmd::FilesChanged {
                            roots_rev: self.roots_rev,
                            paths,
                        })
                        .ok();
                }
            }
            lsp::notification::DidChangeConfiguration::METHOD => {
                self.state_rev += 1;
                self.roots_rev += 1;
                self.latest_state_rev
                    .store(self.state_rev, Ordering::Release);
                cmd_tx
                    .send(WorkerCmd::FilesChanged {
                        roots_rev: self.roots_rev,
                        paths: vec![],
                    })
                    .ok();
            }
            lsp::notification::DidChangeWorkspaceFolders::METHOD => {
                let lsp::DidChangeWorkspaceFoldersParams { event } =
                    serde_json::from_value(notif.params)?;
                let added = workspace_folder_paths(event.added, &self.context)?;
                let removed = workspace_folder_paths(event.removed, &self.context)?;
                if !added.is_empty() || !removed.is_empty() {
                    self.state_rev += 1;
                    self.roots_rev += 1;
                    self.latest_state_rev
                        .store(self.state_rev, Ordering::Release);
                    cmd_tx
                        .send(WorkerCmd::ChangeWorkspaceFolders {
                            roots_rev: self.roots_rev,
                            added,
                            removed,
                        })
                        .ok();
                }
            }
            lsp::notification::Cancel::METHOD => {
                let params: lsp::CancelParams = serde_json::from_value(notif.params)?;
                let id = match params.id {
                    lsp::NumberOrString::Number(id) => RequestId::from(id),
                    lsp::NumberOrString::String(id) => RequestId::from(id),
                };
                if let Some(token) = self.in_flight.remove(&id) {
                    token.cancel();
                    self.context
                        .logger()
                        .verbose(|| format!("Request cancelled id={id}"));
                    self.connection.sender.send(Message::Response(Response {
                        id,
                        response_result: Err(response_error(
                            ErrorCode::RequestCanceled,
                            "Request cancelled",
                        )),
                    }))?;
                } else {
                    self.context.logger().verbose(|| {
                        format!(
                            "Cancellation received id={id}; request already completed or unknown"
                        )
                    });
                }
            }
            _ => {
                self.context.logger().info(format!(
                    "Received an unexpected notification: {}",
                    notif.method
                ));
            }
        }
        Ok(false)
    }

    /// Reloads a buffer left desynced by a rejected change, because a save makes
    /// the on-disk content authoritative. Removes the buffer when the reload
    /// fails so stale text is never trusted again.
    fn resync_desynced_buffer(
        &mut self,
        uri: &lsp::Uri,
        path: &Path,
        text: Option<String>,
        cmd_tx: &Sender<WorkerCmd>,
    ) {
        if !self.buffers.is_desynced(uri) {
            return;
        }
        let reloaded = match text {
            Some(text) => Ok(text),
            None => std::fs::read_to_string(path),
        };
        let documents = match reloaded {
            Ok(text) => {
                self.buffers.resync_contents(uri, text);
                self.context.logger().verbose(|| {
                    format!(
                        "Document save resynchronized uri={} version={:?}",
                        uri.as_str(),
                        self.buffers.get(uri).and_then(Buffer::version),
                    )
                });
                vec![(path.to_path_buf(), self.buffers.get(uri).cloned())]
            }
            Err(error) => {
                self.context.logger().warn(format!(
                    "Could not reload desynced document from disk uri={} ({error}); dropping the buffer",
                    uri.as_str(),
                ));
                self.buffers.remove(uri);
                vec![(path.to_path_buf(), None)]
            }
        };
        self.state_rev += 1;
        self.latest_state_rev
            .store(self.state_rev, Ordering::Release);
        cmd_tx.send(WorkerCmd::DocumentsChanged { documents }).ok();
    }

    fn handle_worker_event(
        &mut self,
        event: WorkerEvent,
        cmd_tx: Option<&Sender<WorkerCmd>>,
    ) -> anyhow::Result<()> {
        match event {
            WorkerEvent::Response {
                id,
                method,
                started,
                result,
            } => {
                // A missing entry means the request was already cancelled and
                // its `RequestCancelled` response already sent.
                if self.in_flight.remove(&id).is_none() {
                    return Ok(());
                }
                let elapsed = started.elapsed().as_secs_f64() * 1000.0;
                match &result {
                    Ok(value) => {
                        if is_summary_method(&method) {
                            self.context.logger().verbose(|| {
                                format!(
                                    "Response method={} id={} {} elapsed_ms={:.3}",
                                    method,
                                    id,
                                    response_summary(&method, value),
                                    elapsed,
                                )
                            });
                        }
                    }
                    Err(error) => {
                        self.context.logger().error(format!(
                            "Request failed method={} id={} code={} message={} elapsed_ms={:.3}",
                            method, id, error.code, error.message, elapsed,
                        ));
                    }
                }
                self.connection.sender.send(Message::Response(Response {
                    id,
                    response_result: result,
                }))?;
            }
            WorkerEvent::Diagnostics {
                state_rev,
                diag_rev,
                is_startup,
                batch,
            } => {
                let current = state_rev == self.state_rev && diag_rev == self.diag_rev;
                match batch {
                    Some(batch) if current => {
                        self.startup_pending = false;
                        if !is_startup {
                            self.pending_check = None;
                        }
                        self.diagnostics.apply_and_flush(batch, &self.context)?;
                        return Ok(());
                    }
                    Some(_) => {
                        self.context.logger().verbose(|| {
                            format!(
                                "Rejected stale diagnostic publication state_rev={state_rev} current_state_rev={} diag_rev={diag_rev} current_diag_rev={}",
                                self.state_rev, self.diag_rev,
                            )
                        });
                    }
                    None => {
                        self.context.logger().verbose(|| {
                            format!(
                                "Diagnostic computation aborted state_rev={state_rev} current_state_rev={} diag_rev={diag_rev} current_diag_rev={}",
                                self.state_rev, self.diag_rev,
                            )
                        });
                    }
                }
                // A launch-time document open can supersede the initial batch
                // before it starts computing, and an abort can leave no batch at
                // all. Recompute at the current revision so workspace errors
                // still surface, unless an edit or save has established a newer
                // baseline.
                if is_startup
                    && self.startup_pending
                    && !self.startup_edited
                    && let Some(cmd_tx) = cmd_tx
                {
                    cmd_tx
                        .send(WorkerCmd::StartupDiagnostics {
                            state_rev: self.state_rev,
                            diag_rev: self.diag_rev,
                        })
                        .ok();
                }
                // A save check can be superseded by a non-edit state change (for
                // example a `.redscript` or dependency watcher event) while it is
                // in flight. Unlike startup diagnostics nothing else recomputes
                // it, so retry at the current revision. An unsaved edit clears
                // `pending_check`, and a newer save advances `diag_rev`; either
                // way this cannot loop.
                if !is_startup
                    && diag_rev == self.diag_rev
                    && let Some(path) = self.pending_check.clone()
                    && let Some(cmd_tx) = cmd_tx
                {
                    cmd_tx
                        .send(WorkerCmd::Check {
                            state_rev: self.state_rev,
                            diag_rev: self.diag_rev,
                            roots_rev: self.roots_rev,
                            path,
                        })
                        .ok();
                }
            }
            WorkerEvent::WatchRoots { roots_rev, roots } => {
                if roots_rev == self.roots_rev {
                    self.update_watchers_with(roots)?;
                }
            }
            WorkerEvent::Error(message) => {
                self.context.logger().error(&message);
                self.context.show_message(lsp::MessageType::ERROR, message);
            }
        }
        Ok(())
    }

    fn handle_watcher_response(&mut self, response: Response) {
        if response.id == RequestId::from("source-watchers".to_owned())
            || response.id == RequestId::from("remove-source-watchers".to_owned())
        {
            if let Err(error) = response.response_result {
                self.context.logger().error(format!(
                    "Could not register source watchers: {}",
                    error.message
                ));
            }
        } else {
            self.context
                .logger()
                .info(format!("Received an unexpected response: {}", response.id));
        }
    }

    /// Whether a watched-file event cannot alter the analyzed sources.
    ///
    /// Open buffers always override on-disk content, so a `CHANGED` or
    /// `CREATED` event for a source file that is currently open is a no-op for
    /// the analysis `SourceMap`. Dropping it avoids a spurious `state_rev` bump
    /// (which would reject an in-flight save check) and a redundant full
    /// workspace rebuild. `.redscript` files are always read from disk, and a
    /// deletion may drop a file that is still open, so both are always kept.
    fn is_redundant_watcher_event(&self, event: &lsp::FileEvent) -> bool {
        if event.typ == lsp::FileChangeType::DELETED {
            return false;
        }
        let Ok(path) = path_from_uri(&event.uri) else {
            return false;
        };
        if path.file_name().is_some_and(|name| name == ".redscript") {
            return false;
        }
        self.buffers.get(&event.uri).is_some()
    }

    fn owned_document(&self, uri: &lsp::Uri) -> anyhow::Result<OwnedDocument> {
        let path = path_from_uri(uri)?;
        let buffer = self.buffers.get(uri).context("URI not found")?.clone();
        Ok(OwnedDocument { path, buffer })
    }

    fn owned_location(
        &self,
        uri: &lsp::Uri,
        pos: lsp::Position,
    ) -> anyhow::Result<OwnedCodeLocation> {
        let doc = self.owned_document(uri)?;
        let pos = doc
            .buffer
            .byte_offset(pos.line, pos.character)
            .context("position not found")?;
        Ok(OwnedCodeLocation { doc, pos })
    }

    fn owned_documents(&self, uris: &[lsp::Uri]) -> Vec<(PathBuf, Option<Buffer>)> {
        uris.iter()
            .filter_map(|uri| match path_from_uri(uri) {
                Ok(path) => Some((path, self.buffers.get(uri).cloned())),
                Err(err) => {
                    self.context.logger().error(format!("{err:#}"));
                    None
                }
            })
            .collect()
    }

    fn parse_worker_request(
        &self,
        method: &str,
        params: Value,
    ) -> Result<WorkerRequest, ResponseError> {
        match method {
            lsp::request::HoverRequest::METHOD => {
                let lsp::HoverParams {
                    text_document_position_params: params,
                    ..
                } = serde_json::from_value(params).map_err(invalid_params)?;
                let loc = self
                    .owned_location(&params.text_document.uri, params.position)
                    .map_err(invalid_params)?;
                Ok(WorkerRequest::Hover(loc))
            }
            lsp::request::Completion::METHOD => {
                let lsp::CompletionParams {
                    text_document_position: params,
                    ..
                } = serde_json::from_value(params).map_err(invalid_params)?;
                let loc = self
                    .owned_location(&params.text_document.uri, params.position)
                    .map_err(invalid_params)?;
                Ok(WorkerRequest::Completion(loc))
            }
            lsp::request::GotoDefinition::METHOD => {
                let lsp::GotoDefinitionParams {
                    text_document_position_params: params,
                    ..
                } = serde_json::from_value(params).map_err(invalid_params)?;
                let loc = self
                    .owned_location(&params.text_document.uri, params.position)
                    .map_err(invalid_params)?;
                Ok(WorkerRequest::GotoDefinition(loc))
            }
            lsp::request::DocumentSymbolRequest::METHOD => {
                let lsp::DocumentSymbolParams { text_document, .. } =
                    serde_json::from_value(params).map_err(invalid_params)?;
                let doc = self
                    .owned_document(&text_document.uri)
                    .map_err(invalid_params)?;
                Ok(WorkerRequest::DocumentSymbols(doc))
            }
            lsp::request::WorkspaceSymbolRequest::METHOD => {
                let lsp::WorkspaceSymbolParams { query, .. } =
                    serde_json::from_value(params).map_err(invalid_params)?;
                Ok(WorkerRequest::WorkspaceSymbol(query))
            }
            lsp::request::Formatting::METHOD => {
                let lsp::DocumentFormattingParams {
                    text_document,
                    options,
                    ..
                } = serde_json::from_value(params).map_err(invalid_params)?;
                let doc = self
                    .owned_document(&text_document.uri)
                    .map_err(invalid_params)?;
                Ok(WorkerRequest::Formatting {
                    doc,
                    // Guard the truncating cast; LSP `tabSize` is a `u32`.
                    tab_size: u16::try_from(options.tab_size).unwrap_or(4).max(1),
                })
            }
            lsp::request::CodeActionRequest::METHOD => {
                let lsp::CodeActionParams {
                    text_document,
                    range,
                    context,
                    ..
                } = serde_json::from_value(params).map_err(invalid_params)?;
                let path = path_from_uri(&text_document.uri).map_err(invalid_params)?;
                let span = self
                    .byte_span(&text_document.uri, range)
                    .map_err(invalid_params)?;
                Ok(WorkerRequest::CodeAction {
                    path,
                    span,
                    context,
                })
            }
            lsp::request::CodeActionResolveRequest::METHOD => {
                let action = serde_json::from_value(params).map_err(invalid_params)?;
                Ok(WorkerRequest::CodeActionResolve(Box::new(action)))
            }
            lsp::request::ResolveCompletionItem::METHOD => {
                let item = serde_json::from_value(params).map_err(invalid_params)?;
                Ok(WorkerRequest::CompletionResolve(Box::new(item)))
            }
            _ => Err(response_error(
                ErrorCode::MethodNotFound,
                format!("Unknown request: {method}"),
            )),
        }
    }

    fn update_watchers(&mut self) -> anyhow::Result<()> {
        if !self.dynamic_watch_files {
            return Ok(());
        }
        let roots = self
            .server
            .as_deref()
            .context("server not running")?
            .watch_roots();
        self.update_watchers_with(roots)
    }

    /// Registers or clears dynamic file watchers for `roots`, skipping work
    /// when they are unchanged. Used by the protocol thread with roots computed
    /// on the worker.
    fn update_watchers_with(&mut self, roots: Vec<PathBuf>) -> anyhow::Result<()> {
        if !self.dynamic_watch_files {
            return Ok(());
        }
        if roots == self.watched_roots {
            return Ok(());
        }
        if !self.watched_roots.is_empty() {
            self.connection.sender.send(Message::Request(lsp_server::Request::new(
                RequestId::from("remove-source-watchers".to_owned()),
                lsp::request::UnregisterCapability::METHOD.to_owned(),
                json!({ "unregisterations": [{ "id": "source-watchers", "method": lsp::notification::DidChangeWatchedFiles::METHOD }] }),
            )))?;
        }
        let watchers: Vec<_> = roots
            .iter()
            .flat_map(|root| {
                let root = root.to_string_lossy().replace('\\', "/");
                let root = root.strip_prefix("//?/").unwrap_or(&root);
                ["**/*.reds", "**/*.[sS][cC][rR][iI][pP][tT]", ".redscript"]
                    .map(|pattern| json!({ "globPattern": format!("{root}/{pattern}") }))
            })
            .collect();
        if !watchers.is_empty() {
            self.connection
                .sender
                .send(Message::Request(lsp_server::Request::new(
                    RequestId::from("source-watchers".to_owned()),
                    lsp::request::RegisterCapability::METHOD.to_owned(),
                    lsp::RegistrationParams {
                        registrations: vec![lsp::Registration {
                            id: "source-watchers".into(),
                            method: lsp::notification::DidChangeWatchedFiles::METHOD.into(),
                            register_options: Some(json!({ "watchers": watchers })),
                        }],
                    },
                )))?;
        }
        self.watched_roots = roots;
        Ok(())
    }

    #[cfg(test)]
    fn dispatch(&mut self, method: &str, params: Value) -> Result<Value, ResponseError> {
        if self.shutdown {
            return Err(response_error(
                ErrorCode::InvalidRequest,
                "Server is shut down",
            ));
        }
        if method == lsp::request::Shutdown::METHOD {
            let () = serde_json::from_value(params).map_err(invalid_params)?;
            self.shutdown = true;
            return Ok(Value::Null);
        }
        let request = self.parse_worker_request(method, params)?;
        let server = self
            .server
            .as_deref_mut()
            .ok_or_else(|| response_error(ErrorCode::InternalError, "server not running"))?;
        execute_request(server, request, &self.context)
    }

    #[cfg(test)]
    fn set_server(&mut self, server: impl LanguageServer + 'static) {
        self.server = Some(Box::new(server));
    }

    fn apply_document_change(&mut self, params: Value) -> anyhow::Result<Option<lsp::Uri>> {
        let lsp::DidChangeTextDocumentParams {
            text_document: doc,
            content_changes,
        } = serde_json::from_value(params)?;
        if !is_file_uri(&doc.uri) {
            self.context.logger().verbose(|| {
                format!(
                    "Document change ignored (non-file URI) uri={} version={}",
                    doc.uri.as_str(),
                    doc.version,
                )
            });
            return Ok(None);
        }
        let current_version = self.buffers.get(&doc.uri).and_then(Buffer::version);
        match self
            .buffers
            .try_change(&doc.uri, doc.version, content_changes)
        {
            Ok(()) => {
                self.context.logger().verbose(|| {
                    format!(
                        "Document change uri={} version={}",
                        doc.uri.as_str(),
                        doc.version,
                    )
                });
                Ok(Some(doc.uri))
            }
            Err(ChangeError::StaleVersion { .. } | ChangeError::NotOpen) => {
                self.context.logger().verbose(|| {
                    format!(
                        "Document change ignored ({}) uri={} version={} current_version={current_version:?}",
                        if current_version.is_some_and(|version| version >= doc.version) {
                            "stale"
                        } else {
                            "not open"
                        },
                        doc.uri.as_str(),
                        doc.version,
                    )
                });
                Ok(None)
            }
            Err(ChangeError::InvalidRange(range)) => {
                let message = format!(
                    "Document change rejected (invalid range {range:?}) uri={} version={} current_version={current_version:?}; reopen or save the document to resynchronize",
                    doc.uri.as_str(),
                    doc.version,
                );
                self.context.logger().error(&message);
                self.context.show_message(lsp::MessageType::ERROR, message);
                Ok(None)
            }
        }
    }

    fn document(&self, uri: &lsp::Uri) -> anyhow::Result<Document<'_>> {
        let path = path_from_uri(uri)?;
        let content = self.buffers.get(uri).context("URI not found")?;
        Ok(Document::new(path, content))
    }

    fn byte_span(&self, uri: &lsp::Uri, range: lsp::Range) -> anyhow::Result<Range<u32>> {
        let document = self.document(uri)?;
        let start = document
            .buffer()
            .byte_offset(range.start.line, range.start.character)
            .context("start position not found")?;
        let end = document
            .buffer()
            .byte_offset(range.end.line, range.end.character)
            .context("end position not found")?;
        Ok(start..end)
    }
}

fn log_initialization(context: &LspContext, params: &lsp::InitializeParams) {
    context.logger().info(format!(
        "Initializing {} version={} client={:?} workspace_folders={:?}",
        env!("CARGO_PKG_NAME"),
        env!("CARGO_PKG_VERSION"),
        params.client_info,
        params.workspace_folders.as_ref().map(|folders| folders
            .iter()
            .map(|folder| folder.uri.as_str())
            .collect::<Vec<_>>()),
    ));
}

fn response_summary(method: &str, value: &Value) -> String {
    if method == lsp::request::Completion::METHOD {
        let count = value
            .as_array()
            .or_else(|| value.get("items").and_then(Value::as_array))
            .map_or(0, Vec::len);
        format!("completion_count={count}")
    } else {
        let empty = match value.get("contents") {
            None | Some(Value::Null) => true,
            Some(Value::String(text)) => text.is_empty(),
            Some(Value::Array(items)) => items.is_empty(),
            Some(contents) => contents
                .get("value")
                .and_then(Value::as_str)
                .is_some_and(str::is_empty),
        };
        format!("hover={}", if empty { "empty" } else { "nonempty" })
    }
}

/// Requests whose logs summarize the response shape instead of echoing it.
fn is_summary_method(method: &str) -> bool {
    matches!(
        method,
        lsp::request::HoverRequest::METHOD | lsp::request::Completion::METHOD
    )
}

/// Logs the redacted request metadata for hover/completion, mirroring what the
/// synchronous test request path records.
fn log_request_metadata(context: &LspContext, request: &lsp_server::Request) {
    if !is_summary_method(&request.method) {
        return;
    }
    let params = &request.params;
    context.logger().verbose(|| {
        format!(
            "Request method={} id={} uri={} line={:?} character={:?}",
            request.method,
            request.id,
            params
                .pointer("/textDocument/uri")
                .and_then(Value::as_str)
                .unwrap_or("<missing>"),
            params.pointer("/position/line").and_then(Value::as_u64),
            params
                .pointer("/position/character")
                .and_then(Value::as_u64),
        )
    });
    if request.method == lsp::request::Completion::METHOD {
        context.logger().verbose(|| {
            format!(
                "Completion context id={} trigger_kind={:?} trigger_character={:?}",
                request.id,
                params
                    .pointer("/context/triggerKind")
                    .and_then(Value::as_u64),
                params
                    .pointer("/context/triggerCharacter")
                    .and_then(Value::as_str),
            )
        });
    }
}

pub trait LanguageServer: Send {
    fn watch_roots(&self) -> Vec<PathBuf>;
    fn document_changed(
        &mut self,
        path: PathBuf,
        buffer: Option<&Buffer>,
        ctx: &LspContext,
    ) -> anyhow::Result<()>;
    /// Apply a batch of document changes. The default implementation forwards to
    /// [`LanguageServer::document_changed`] one document at a time; servers that
    /// can coalesce the resulting work should override this to do a single pass.
    fn documents_changed(
        &mut self,
        documents: &[(PathBuf, Option<&Buffer>)],
        ctx: &LspContext,
    ) -> anyhow::Result<()> {
        for (path, buffer) in documents {
            self.document_changed(path.clone(), *buffer, ctx)?;
        }
        Ok(())
    }
    fn files_changed(&mut self, paths: Vec<PathBuf>, ctx: &LspContext) -> anyhow::Result<()>;
    fn check(&mut self, path: PathBuf, ctx: &LspContext)
    -> anyhow::Result<Option<DiagnosticBatch>>;
    /// Like [`LanguageServer::check`], but lets `should_abort` stop work that a
    /// newer save has superseded. The default ignores it and calls [`Self::check`].
    fn check_cancellable(
        &mut self,
        path: PathBuf,
        ctx: &LspContext,
        should_abort: &(dyn Fn() -> bool + Sync),
    ) -> anyhow::Result<Option<DiagnosticBatch>> {
        let _ = should_abort;
        self.check(path, ctx)
    }
    /// Computes the initial workspace diagnostics without publishing them.
    ///
    /// The default implementation reports nothing; servers with real analysis
    /// return a batch that the protocol thread commits only if it is still
    /// current. `should_abort` lets the computation stop early once a newer
    /// edit has superseded it.
    fn startup_diagnostics(
        &mut self,
        _ctx: &LspContext,
        _should_abort: &(dyn Fn() -> bool + Sync),
    ) -> anyhow::Result<Option<DiagnosticBatch>> {
        Ok(None)
    }
    fn change_workspace_folders(
        &mut self,
        added: Vec<PathBuf>,
        removed: Vec<PathBuf>,
        ctx: &LspContext,
    ) -> anyhow::Result<()>;
    fn hover(&self, loc: CodeLocation<'_>, ctx: &LspContext) -> anyhow::Result<Option<lsp::Hover>>;
    fn completion(
        &self,
        loc: CodeLocation<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<Arc<lsp::CompletionResponse>>;
    /// Returns the completion response adapted to the client's presentation
    /// capabilities. The default clones the response and adapts it; servers that
    /// cache their completion responses should override this to reuse the
    /// adapted form instead of re-cloning and re-adapting it per request.
    fn completion_for_client(
        &self,
        loc: CodeLocation<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<Arc<lsp::CompletionResponse>> {
        let mut response = self.completion(loc, ctx)?.as_ref().clone();
        ctx.adapt_completion(&mut response);
        Ok(Arc::new(response))
    }
    /// Resolves the deferred properties of a completion item. The default
    /// returns the item unchanged; servers that defer documentation override it.
    fn completion_resolve(
        &self,
        item: lsp::CompletionItem,
        _ctx: &LspContext,
    ) -> anyhow::Result<lsp::CompletionItem> {
        Ok(item)
    }
    fn goto_definition(
        &self,
        loc: CodeLocation<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::GotoDefinitionResponse>;
    fn document_symbols(
        &self,
        doc: Document<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::DocumentSymbolResponse>;
    fn workspace_symbol(
        &self,
        query: &str,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::WorkspaceSymbolResponse>;
    fn format(
        &self,
        doc: Document<'_>,
        tab_size: u16,
        ctx: &LspContext,
    ) -> anyhow::Result<Vec<lsp::TextEdit>>;
    fn code_action(
        &self,
        path: PathBuf,
        span: Range<u32>,
        context: lsp::CodeActionContext,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::CodeActionResponse>;
    fn code_action_resolve(
        &self,
        action: lsp::CodeAction,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::CodeAction>;
}

#[derive(Debug)]
pub struct Options {
    pub workspace_folders: Vec<PathBuf>,
    pub init_options: Option<Value>,
}

impl Options {
    fn new(workspace_folders: Vec<PathBuf>, init_options: Option<Value>) -> Self {
        Self {
            workspace_folders,
            init_options,
        }
    }
}

fn capabilities() -> lsp::ServerCapabilities {
    lsp::ServerCapabilities {
        text_document_sync: Some(lsp::TextDocumentSyncCapability::Options(
            lsp::TextDocumentSyncOptions {
                open_close: Some(true),
                change: Some(lsp::TextDocumentSyncKind::INCREMENTAL),
                save: Some(lsp::TextDocumentSyncSaveOptions::Supported(true)),
                ..Default::default()
            },
        )),
        completion_provider: Some(lsp::CompletionOptions {
            trigger_characters: Some(vec![".".to_owned()]),
            completion_item: Some(lsp::CompletionOptionsCompletionItem {
                label_details_support: Some(true),
            }),
            resolve_provider: Some(true),
            ..Default::default()
        }),
        hover_provider: Some(lsp::HoverProviderCapability::Simple(true)),
        definition_provider: Some(lsp::OneOf::Left(true)),
        workspace: Some(lsp::WorkspaceServerCapabilities {
            workspace_folders: Some(lsp::WorkspaceFoldersServerCapabilities {
                supported: Some(true),
                change_notifications: Some(lsp::OneOf::Left(true)),
            }),
            ..Default::default()
        }),
        workspace_symbol_provider: Some(lsp::OneOf::Left(true)),
        document_symbol_provider: Some(lsp::OneOf::Left(true)),
        document_formatting_provider: Some(lsp::OneOf::Left(true)),
        code_action_provider: Some(lsp::CodeActionProviderCapability::Options(
            lsp::CodeActionOptions {
                code_action_kinds: Some(vec![lsp::CodeActionKind::QUICKFIX]),
                resolve_provider: Some(true),
                ..Default::default()
            },
        )),
        ..Default::default()
    }
}

#[cfg(test)]
fn presentation_capabilities(formats: Value, enabled: bool) -> lsp::ClientCapabilities {
    serde_json::from_value(json!({
        "textDocument": {
            "completion": {"completionItem": {
                "snippetSupport": enabled,
                "labelDetailsSupport": enabled,
                "documentationFormat": formats
            }},
            "hover": {"contentFormat": formats}
        }
    }))
    .unwrap()
}

#[cfg(test)]
mod tests;
