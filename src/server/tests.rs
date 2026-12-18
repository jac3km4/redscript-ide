use std::collections::BTreeMap;
use std::sync::{Barrier, Mutex};
use std::time::Duration;

use super::uri::uri_from_path;
use super::*;

#[derive(Default)]
struct StubServer {
    hover: Option<Option<lsp::Hover>>,
    completion: Option<lsp::CompletionResponse>,
    document_symbols: Option<lsp::DocumentSymbolResponse>,
    allow_document_changes: bool,
    events: Option<Arc<Mutex<Vec<String>>>>,
    watch_roots: Vec<PathBuf>,
    code_actions: Vec<lsp::CodeAction>,
    startup_batch: Option<DiagnosticBatch>,
    /// When set, the first startup call waits on these barriers before
    /// deciding whether to abort, so tests can supersede it deterministically.
    startup_entered: Option<Arc<Barrier>>,
    startup_release: Option<Arc<Barrier>>,
    abort_startup: bool,
}

impl LanguageServer for StubServer {
    fn watch_roots(&self) -> Vec<PathBuf> {
        if let Some(events) = &self.events {
            events.lock().unwrap().push("watchers".into());
        }
        self.watch_roots.clone()
    }

    fn document_changed(
        &mut self,
        _path: PathBuf,
        buffer: Option<&Buffer>,
        _ctx: &LspContext,
    ) -> anyhow::Result<()> {
        assert!(self.allow_document_changes, "unexpected document change");
        if let Some(events) = &self.events {
            let buffer = buffer.unwrap();
            events.lock().unwrap().push(format!(
                "change:{}:{:?}",
                buffer.contents(),
                buffer.version(),
            ));
        }
        Ok(())
    }

    fn files_changed(&mut self, paths: Vec<PathBuf>, _ctx: &LspContext) -> anyhow::Result<()> {
        assert!(self.allow_document_changes, "unexpected file change");
        if let Some(events) = &self.events {
            events
                .lock()
                .unwrap()
                .push(format!("files:{}", paths.len()));
        }
        Ok(())
    }

    fn check(
        &mut self,
        _path: PathBuf,
        _ctx: &LspContext,
    ) -> anyhow::Result<Option<DiagnosticBatch>> {
        assert!(self.allow_document_changes, "unexpected check");
        if let Some(events) = &self.events {
            events.lock().unwrap().push("save".into());
        }
        Ok(None)
    }

    fn startup_diagnostics(
        &mut self,
        _ctx: &LspContext,
        should_abort: &(dyn Fn() -> bool + Sync),
    ) -> anyhow::Result<Option<DiagnosticBatch>> {
        if let Some(events) = &self.events {
            events.lock().unwrap().push("startup".into());
        }
        // Only the first attempt blocks, so a retry can proceed unattended.
        if let Some(entered) = self.startup_entered.take() {
            entered.wait();
        }
        if let Some(release) = self.startup_release.take() {
            release.wait();
        }
        if self.abort_startup && should_abort() {
            return Ok(None);
        }
        Ok(self.startup_batch.clone())
    }

    fn change_workspace_folders(
        &mut self,
        added: Vec<PathBuf>,
        removed: Vec<PathBuf>,
        _ctx: &LspContext,
    ) -> anyhow::Result<()> {
        if let Some(events) = &self.events {
            events
                .lock()
                .unwrap()
                .push(format!("folders:{}:{}", added.len(), removed.len()));
        }
        self.watch_roots.retain(|root| !removed.contains(root));
        self.watch_roots.extend(added);
        Ok(())
    }

    fn hover(
        &self,
        loc: CodeLocation<'_>,
        _ctx: &LspContext,
    ) -> anyhow::Result<Option<lsp::Hover>> {
        if let Some(events) = &self.events {
            events
                .lock()
                .unwrap()
                .push(format!("hover:{}", loc.doc().buffer().contents()));
        }
        self.hover.clone().context("stub handler failed")
    }

    fn completion(
        &self,
        _loc: CodeLocation<'_>,
        _ctx: &LspContext,
    ) -> anyhow::Result<Arc<lsp::CompletionResponse>> {
        Ok(Arc::new(
            self.completion
                .clone()
                .unwrap_or_else(|| lsp::CompletionResponse::Array(vec![])),
        ))
    }

    fn goto_definition(
        &self,
        _loc: CodeLocation<'_>,
        _ctx: &LspContext,
    ) -> anyhow::Result<lsp::GotoDefinitionResponse> {
        Ok(lsp::GotoDefinitionResponse::Array(vec![]))
    }

    fn document_symbols(
        &self,
        doc: Document<'_>,
        _ctx: &LspContext,
    ) -> anyhow::Result<lsp::DocumentSymbolResponse> {
        if let Some(events) = &self.events {
            events
                .lock()
                .unwrap()
                .push(format!("document_symbols:{}", doc.buffer().contents()));
        }
        Ok(self
            .document_symbols
            .clone()
            .unwrap_or_else(|| lsp::DocumentSymbolResponse::Nested(vec![])))
    }

    fn workspace_symbol(
        &self,
        _query: &str,
        _ctx: &LspContext,
    ) -> anyhow::Result<lsp::WorkspaceSymbolResponse> {
        Ok(lsp::WorkspaceSymbolResponse::Flat(vec![]))
    }

    fn format(
        &self,
        _doc: Document<'_>,
        _tab_size: u16,
        _ctx: &LspContext,
    ) -> anyhow::Result<Vec<lsp::TextEdit>> {
        Ok(vec![])
    }

    fn code_action(
        &self,
        _path: PathBuf,
        span: Range<u32>,
        context: lsp::CodeActionContext,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::CodeActionResponse> {
        if let Some(events) = &self.events {
            events.lock().unwrap().push(format!(
                "code_action:{span:?}:{}",
                serde_json::to_string(&context)?
            ));
        }
        self.code_actions
            .iter()
            .cloned()
            .map(|action| {
                let action = if ctx.supports_code_action_resolve_edit() {
                    action
                } else {
                    let mut action = self.code_action_resolve(action, ctx)?;
                    action.data = None;
                    action
                };
                Ok(lsp::CodeActionOrCommand::CodeAction(action))
            })
            .collect()
    }

    fn code_action_resolve(
        &self,
        mut action: lsp::CodeAction,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::CodeAction> {
        let Some(data) = action.data.clone() else {
            return Ok(action);
        };
        if data.get("stale").and_then(Value::as_bool).unwrap_or(false) {
            action.edit = None;
            if ctx.supports_code_action_disabled() {
                action.disabled = Some(lsp::CodeActionDisabled {
                    reason: "stale".into(),
                });
            }
            return Ok(action);
        }
        action.edit = Some(stub_workspace_edit(ctx));
        Ok(action)
    }
}

fn stub_workspace_edit(ctx: &LspContext) -> lsp::WorkspaceEdit {
    let uri: lsp::Uri = "file:///C:/test.reds".parse().unwrap();
    let edit = lsp::TextEdit::new(lsp::Range::default(), "fixed".into());
    if ctx.supports_workspace_edit_document_changes() {
        lsp::WorkspaceEdit {
            document_changes: Some(lsp::DocumentChanges::Edits(vec![lsp::TextDocumentEdit {
                text_document: lsp::OptionalVersionedTextDocumentIdentifier {
                    uri,
                    version: Some(1),
                },
                edits: vec![lsp::OneOf::Left(edit)],
            }])),
            ..Default::default()
        }
    } else {
        #[allow(clippy::mutable_key_type)]
        let changes = [(uri, vec![edit])].into_iter().collect();
        lsp::WorkspaceEdit {
            changes: Some(changes),
            ..Default::default()
        }
    }
}

fn memory_server() -> (LspServer<'static>, Connection) {
    let (connection, client) = Connection::memory();
    let context = LspContext::new(connection.sender.clone());
    let mut buffers = Buffers::default();
    buffers.open("file:///C:/test.reds".parse().unwrap(), "é😀test".into(), 1);
    (
        LspServer::new(
            connection,
            Box::<StubServer>::default(),
            context,
            buffers,
            false,
            false,
        ),
        client,
    )
}

#[test]
fn dispatch_negotiates_hover_and_both_completion_shapes_without_changing_source() {
    let params = json!({
        "textDocument": {"uri": "file:///C:/test.reds"},
        "position": {"line": 0, "character": 3}
    });
    let hover = json!({
        "contents": {"kind": "markdown", "value": "### Field\n```value: Int32```\n---\nDocs.\n"},
        "range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 3}}
    });
    let items = json!([{
            "label": "Foo",
            "labelDetails": {"detail": "(value: Int32) -> Bool"},
            "detail": "(value: Int32) -> Bool",
            "kind": 2,
            "insertText": "Foo(${1:value})",
            "insertTextFormat": 2,
            "documentation": {"kind": "markdown", "value": "---\nDocs with `code`.\n"}
        }, {"label": "value", "insertText": "value", "insertTextFormat": 1}]);
    for list in [false, true] {
        let source = if list {
            json!({"isIncomplete": true, "items": items})
        } else {
            items.clone()
        };
        let (mut server, _client) = memory_server();
        server.set_server(StubServer {
            hover: Some(Some(serde_json::from_value(hover.clone()).unwrap())),
            completion: Some(serde_json::from_value(source.clone()).unwrap()),
            ..Default::default()
        });
        // Repeated requests with changing capabilities must not mutate semantic results.
        for formats in [
            json!([]),
            json!(["markdown", "plaintext"]),
            json!(["plaintext", "markdown"]),
        ] {
            let markdown = formats == json!(["markdown", "plaintext"]);
            server
                .context
                .set_presentation_capabilities(&presentation_capabilities(formats, markdown));
            let result = server
                .dispatch(lsp::request::Completion::METHOD, params.clone())
                .unwrap();
            let result_items = if list { &result["items"] } else { &result };
            if markdown {
                assert_eq!(result, source);
            } else {
                assert_eq!(result_items[0]["insertText"], "Foo");
                assert_eq!(result_items[0]["insertTextFormat"], 1);
                assert!(result_items[0].get("labelDetails").is_none());
                assert_eq!(result_items[0]["detail"], items[0]["detail"]);
                assert_eq!(
                    result_items[0]["documentation"],
                    json!({"kind": "plaintext", "value": "Docs with code."})
                );
                assert_eq!(result_items[1], items[1]);
                if list {
                    assert_eq!(result["isIncomplete"], true);
                }
            }
            let result = server
                .dispatch(lsp::request::HoverRequest::METHOD, params.clone())
                .unwrap();
            assert_eq!(result["range"], hover["range"]);
            if markdown {
                assert_eq!(result, hover);
            } else {
                assert_eq!(
                    result["contents"],
                    json!({"kind": "plaintext", "value": "Field\nvalue: Int32\n\nDocs."})
                );
            }
        }
    }
}

#[test]
fn document_symbol_dispatch_negotiates_hierarchy_and_advertises_provider() {
    let uri = "file:///C:/test.reds";
    let range = json!({
        "start": {"line": 0, "character": 0},
        "end": {"line": 0, "character": 7}
    });
    // The buffer is é😀test: test starts at UTF-16 column 3, not byte offset 6.
    let selection = json!({
        "start": {"line": 0, "character": 3},
        "end": {"line": 0, "character": 7}
    });
    let source = json!([{
        "name": "é😀", "detail": "class", "kind": 5,
        "range": range, "selectionRange": selection,
        "children": [{
            "name": "test", "kind": 6, "tags": [1], "deprecated": true,
            "range": selection, "selectionRange": selection,
            "children": [{
                "name": "local", "kind": 13,
                "range": selection, "selectionRange": selection
            }]
        }]
    }, {
        "name": "top", "kind": 12,
        "range": selection, "selectionRange": selection
    }]);
    let flat = json!([
        {"name": "é😀", "kind": 5, "location": {"uri": uri, "range": range}},
        {"name": "test", "kind": 6, "tags": [1], "deprecated": true,
         "location": {"uri": uri, "range": selection}, "containerName": "é😀"},
        {"name": "local", "kind": 13,
         "location": {"uri": uri, "range": selection}, "containerName": "test"},
        {"name": "top", "kind": 12, "location": {"uri": uri, "range": selection}}
    ]);
    let (mut server, _client) = memory_server();
    let events = Arc::new(Mutex::new(vec![]));
    server.set_server(StubServer {
        document_symbols: Some(serde_json::from_value(source.clone()).unwrap()),
        events: Some(events.clone()),
        ..Default::default()
    });
    let params = json!({"textDocument": {"uri": uri}});
    // Cover default capabilities, explicit support, explicit denial, and reset.
    for support in [None, Some(true), Some(false), Some(true), None] {
        if let Some(support) = support {
            server.context.set_presentation_capabilities(
                &serde_json::from_value(json!({"textDocument": {"documentSymbol": {
                    "hierarchicalDocumentSymbolSupport": support
                }}}))
                .unwrap(),
            );
        } else {
            server
                .context
                .set_presentation_capabilities(&lsp::ClientCapabilities::default());
        }
        let result = server
            .dispatch(lsp::request::DocumentSymbolRequest::METHOD, params.clone())
            .unwrap();
        let expected = if support == Some(true) {
            &source
        } else {
            &flat
        };
        assert_eq!(&result, expected);
    }
    assert_eq!(
        &*events.lock().unwrap(),
        &vec!["document_symbols:é😀test".to_owned(); 5]
    );
    let capabilities = serde_json::to_value(capabilities()).unwrap();
    assert_eq!(capabilities["documentSymbolProvider"], true);

    // A server already returning SymbolInformation needs no adaptation.
    server.set_server(StubServer {
        document_symbols: Some(lsp::DocumentSymbolResponse::Flat(
            serde_json::from_value(flat.clone()).unwrap(),
        )),
        ..Default::default()
    });
    assert_eq!(
        server
            .dispatch(lsp::request::DocumentSymbolRequest::METHOD, params)
            .unwrap(),
        flat
    );
}

#[test]
fn code_action_dispatch_preserves_context_and_converts_utf16_range() {
    let (mut server, _client) = memory_server();
    let events = Arc::new(Mutex::new(vec![]));
    server.set_server(StubServer {
        events: Some(events.clone()),
        ..Default::default()
    });
    let context = json!({
        "diagnostics": [{"range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 3}}, "message": "test"}],
        "only": ["quickfix"],
        "triggerKind": 1
    });
    let result = server
        .dispatch(
            lsp::request::CodeActionRequest::METHOD,
            json!({
                "textDocument": {"uri": "file:///C:/test.reds"},
                "range": {"start": {"line": 0, "character": 1}, "end": {"line": 0, "character": 3}},
                "context": context
            }),
        )
        .unwrap();
    assert_eq!(result, json!([]));
    let expected: lsp::CodeActionContext = serde_json::from_value(context).unwrap();
    assert_eq!(
        &*events.lock().unwrap(),
        &[format!(
            "code_action:2..6:{}",
            serde_json::to_string(&expected).unwrap()
        )]
    );
    let capabilities = serde_json::to_value(capabilities()).unwrap();
    assert_eq!(
        capabilities["codeActionProvider"]["codeActionKinds"],
        json!(["quickfix"])
    );
    assert_eq!(capabilities["codeActionProvider"]["resolveProvider"], true);
}

#[test]
fn code_action_dispatch_inlines_edits_without_lazy_edit_support() {
    let (mut server, _client) = memory_server();
    server.set_server(StubServer {
        code_actions: vec![lsp::CodeAction {
            title: "Fix".into(),
            kind: Some(lsp::CodeActionKind::QUICKFIX),
            data: Some(json!({"fix": 1})),
            ..Default::default()
        }],
        ..Default::default()
    });
    server
        .context
        .set_code_action_capabilities(&lsp::ClientCapabilities::default());
    let actions = server
        .dispatch(
            lsp::request::CodeActionRequest::METHOD,
            code_action_params(),
        )
        .unwrap();
    let actions = actions.as_array().unwrap();
    assert_eq!(actions.len(), 1);
    assert!(actions[0]["data"].is_null());
    assert!(actions[0]["edit"]["changes"].is_object());
    assert!(actions[0]["edit"].get("documentChanges").is_none());
}

#[test]
fn code_action_dispatch_and_resolve_negotiate_lazy_edits() {
    let (mut server, _client) = memory_server();
    server.set_server(StubServer {
        code_actions: vec![lsp::CodeAction {
            title: "Fix".into(),
            kind: Some(lsp::CodeActionKind::QUICKFIX),
            data: Some(json!({"fix": 1})),
            ..Default::default()
        }],
        ..Default::default()
    });
    server.context.set_code_action_capabilities(
        &serde_json::from_value(json!({
            "textDocument": {"codeAction": {
                "codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}},
                "dataSupport": true,
                "resolveSupport": {"properties": ["edit"]},
                "disabledSupport": true
            }},
            "workspace": {"workspaceEdit": {"documentChanges": true}}
        }))
        .unwrap(),
    );
    let actions = server
        .dispatch(
            lsp::request::CodeActionRequest::METHOD,
            code_action_params(),
        )
        .unwrap();
    let actions = actions.as_array().unwrap();
    assert_eq!(actions.len(), 1);
    assert_eq!(actions[0]["data"], json!({"fix": 1}));
    assert!(actions[0].get("edit").is_none());

    let resolved = server
        .dispatch(
            lsp::request::CodeActionResolveRequest::METHOD,
            actions[0].clone(),
        )
        .unwrap();
    assert_eq!(resolved["data"], json!({"fix": 1}));
    assert!(resolved["edit"]["documentChanges"].is_array());
    assert!(resolved["edit"].get("changes").is_none());
}

#[test]
fn code_action_resolve_honors_workspace_edit_and_disabled_capabilities() {
    let (mut server, _client) = memory_server();
    let action = |data: Value| lsp::CodeAction {
        title: "Fix".into(),
        kind: Some(lsp::CodeActionKind::QUICKFIX),
        data: Some(data),
        ..Default::default()
    };

    // Resolve support without `documentChanges` produces a `changes` edit.
    server.set_server(StubServer {
        code_actions: vec![action(json!({"fix": 1}))],
        ..Default::default()
    });
    server.context.set_code_action_capabilities(
        &serde_json::from_value(json!({
            "textDocument": {"codeAction": {
                "codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}},
                "dataSupport": true,
                "resolveSupport": {"properties": ["edit"]}
            }}
        }))
        .unwrap(),
    );
    let actions = server
        .dispatch(
            lsp::request::CodeActionRequest::METHOD,
            code_action_params(),
        )
        .unwrap();
    let resolved = server
        .dispatch(
            lsp::request::CodeActionResolveRequest::METHOD,
            actions.as_array().unwrap()[0].clone(),
        )
        .unwrap();
    assert!(resolved["edit"]["changes"].is_object());
    assert!(resolved["edit"].get("documentChanges").is_none());

    // A stale fix is disabled only when the client advertises disabledSupport.
    for (disabled_support, expect_disabled) in [(false, false), (true, true)] {
        server.set_server(StubServer {
            code_actions: vec![action(json!({"stale": true}))],
            ..Default::default()
        });
        server.context.set_code_action_capabilities(
            &serde_json::from_value(json!({
                "textDocument": {"codeAction": {
                    "codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}},
                    "dataSupport": true,
                    "disabledSupport": disabled_support,
                    "resolveSupport": {"properties": ["edit"]}
                }}
            }))
            .unwrap(),
        );
        let actions = server
            .dispatch(
                lsp::request::CodeActionRequest::METHOD,
                code_action_params(),
            )
            .unwrap();
        let resolved = server
            .dispatch(
                lsp::request::CodeActionResolveRequest::METHOD,
                actions.as_array().unwrap()[0].clone(),
            )
            .unwrap();
        assert!(resolved.get("edit").is_none());
        assert_eq!(resolved.get("disabled").is_some(), expect_disabled);
    }
}

fn send_request(client: &Connection, id: i32, method: &str, params: Value) {
    client
        .sender
        .send(Message::Request(lsp_server::Request::new(
            id.into(),
            method.into(),
            params,
        )))
        .unwrap();
}

fn send_exit(client: &Connection) {
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::Exit::METHOD.into(),
            Value::Null,
        )))
        .unwrap();
}

fn receive_response(client: &Connection, id: i32) -> Response {
    let response = loop {
        match client
            .receiver
            .recv_timeout(Duration::from_secs(2))
            .unwrap()
        {
            Message::Response(response) => break response,
            Message::Notification(notification) => {
                assert_eq!(notification.method, lsp::notification::LogMessage::METHOD);
            }
            message => panic!("expected response or log, got {message:?}"),
        }
    };
    assert_eq!(response.id, RequestId::from(id));
    response
}

fn receive_log(client: &Connection, typ: lsp::MessageType) -> String {
    let Message::Notification(notification) = client
        .receiver
        .recv_timeout(Duration::from_secs(2))
        .unwrap()
    else {
        panic!("expected log notification");
    };
    assert_eq!(notification.method, lsp::notification::LogMessage::METHOD);
    let params: lsp::LogMessageParams = serde_json::from_value(notification.params).unwrap();
    assert_eq!(params.typ, typ);
    params.message
}

fn receive_show_message(client: &Connection, typ: lsp::MessageType) -> String {
    let Message::Notification(notification) = client
        .receiver
        .recv_timeout(Duration::from_secs(2))
        .unwrap()
    else {
        panic!("expected showMessage notification");
    };
    assert_eq!(notification.method, lsp::notification::ShowMessage::METHOD);
    let params: lsp::ShowMessageParams = serde_json::from_value(notification.params).unwrap();
    assert_eq!(params.typ, typ);
    params.message
}

fn receive_request(client: &Connection) -> lsp_server::Request {
    loop {
        match client
            .receiver
            .recv_timeout(Duration::from_secs(2))
            .unwrap()
        {
            Message::Request(request) => return request,
            Message::Notification(notification) => {
                assert_eq!(notification.method, lsp::notification::LogMessage::METHOD);
            }
            message => panic!("expected request, got {message:?}"),
        }
    }
}

fn register_watcher_globs(params: &Value) -> Vec<String> {
    let mut globs = Vec::new();
    for registration in params["registrations"].as_array().unwrap() {
        for watcher in registration["registerOptions"]["watchers"]
            .as_array()
            .unwrap()
        {
            globs.push(watcher["globPattern"].as_str().unwrap().to_owned());
        }
    }
    globs
}

fn code_action_params() -> Value {
    json!({
        "textDocument": {"uri": "file:///C:/test.reds"},
        "range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
        "context": {"diagnostics": []}
    })
}

fn record_changes(server: &mut LspServer<'_>) -> Arc<Mutex<Vec<String>>> {
    let events = Arc::new(Mutex::new(Vec::new()));
    server.set_server(StubServer {
        allow_document_changes: true,
        events: Some(events.clone()),
        ..Default::default()
    });
    events
}

fn queue_change(client: &Connection, uri: &str, version: i32, changes: Value) {
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidChangeTextDocument::METHOD.into(),
            json!({
                "textDocument": { "uri": uri, "version": version },
                "contentChanges": changes,
            }),
        )))
        .unwrap();
}

fn queue_shutdown(client: &Connection) {
    send_request(client, 99, lsp::request::Shutdown::METHOD, Value::Null);
    send_exit(client);
}

#[test]
fn queued_changes_apply_incrementally_and_rebuild_once_per_batch() {
    let (mut server, client) = memory_server();
    let events = record_changes(&mut server);
    server.dynamic_watch_files = true;
    let uri = "file:///C:/test.reds";
    let other = "file:///C:/other.reds";
    server
        .buffers
        .open(other.parse().unwrap(), "other".into(), 1);
    queue_change(
        &client,
        uri,
        2,
        json!([{
            "range": { "start": { "line": 0, "character": 1 }, "end": { "line": 0, "character": 3 } },
            "text": "AB"
        }]),
    );
    queue_change(&client, other, 2, json!([{ "text": "second" }]));
    queue_change(
        &client,
        uri,
        3,
        json!([
            {
                "range": { "start": { "line": 0, "character": 2 }, "end": { "line": 0, "character": 4 } },
                "text": "C"
            },
            {
                "range": { "start": { "line": 0, "character": 3 }, "end": { "line": 0, "character": 3 } },
                "text": "!"
            }
        ]),
    );
    queue_shutdown(&client);

    server.run().unwrap();

    assert_eq!(
        *events.lock().unwrap(),
        [
            "change:éAC!est:Some(3)",
            "change:second:Some(2)",
            // Edits only change overlays, never the watched roots.
        ]
    );
    for version in [2, 2, 3] {
        let log = receive_log(&client, lsp::MessageType::INFO);
        assert!(log.starts_with("Document change uri="), "{log}");
        assert!(log.contains(&format!("version={version}")), "{log}");
    }
}

#[test]
fn queued_changes_do_not_cross_requests_or_other_notifications() {
    let (mut server, client) = memory_server();
    let events = record_changes(&mut server);
    let uri = "file:///C:/test.reds";
    queue_change(&client, uri, 2, json!([{ "text": "before request" }]));
    send_request(
        &client,
        1,
        lsp::request::HoverRequest::METHOD,
        json!({
            "textDocument": { "uri": uri },
            "position": { "line": 0, "character": 0 }
        }),
    );
    queue_change(&client, uri, 3, json!([{ "text": "before save" }]));
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidSaveTextDocument::METHOD.into(),
            json!({ "textDocument": { "uri": uri } }),
        )))
        .unwrap();
    queue_change(&client, uri, 4, json!([{ "text": "after save" }]));
    queue_shutdown(&client);

    server.run().unwrap();

    assert_eq!(
        *events.lock().unwrap(),
        [
            "change:before request:Some(2)",
            "hover:before request",
            "change:before save:Some(3)",
            "save",
            "change:after save:Some(4)",
        ]
    );
    receive_response(&client, 1);
    receive_response(&client, 99);
}

#[test]
fn queued_changes_validate_each_version_and_preserve_ignored_logs() {
    let (mut server, client) = memory_server();
    let events = record_changes(&mut server);
    let uri = "file:///C:/test.reds";
    queue_change(&client, uri, 3, json!([{ "text": "accepted" }]));
    queue_change(&client, uri, 2, json!([{ "text": "stale" }]));
    queue_change(&client, uri, 3, json!([{ "text": "equal" }]));
    queue_change(
        &client,
        uri,
        4,
        json!([{
            "range": { "start": { "line": 0, "character": 8 }, "end": { "line": 0, "character": 8 } },
            "text": "!"
        }]),
    );
    queue_change(
        &client,
        "file:///C:/closed.reds",
        5,
        json!([{ "text": "closed" }]),
    );
    queue_shutdown(&client);

    server.run().unwrap();

    assert_eq!(*events.lock().unwrap(), ["change:accepted!:Some(4)"]);
    let buffer = server.buffers.get(&uri.parse().unwrap()).unwrap();
    assert_eq!(buffer.contents().to_string(), "accepted!");
    assert_eq!(buffer.version(), Some(4));
    for expected in [
        "Document change uri=",
        "Document change ignored (stale)",
        "Document change ignored (stale)",
        "Document change uri=",
        "Document change ignored (not open)",
    ] {
        let log = receive_log(&client, lsp::MessageType::INFO);
        assert!(log.starts_with(expected), "{log}");
        if expected.ends_with("(stale)") {
            assert!(log.contains("current_version=Some(3)"), "{log}");
        }
    }
}

#[test]
fn queued_changes_skip_rejected_versions_and_still_coalesce_per_uri() {
    let (mut server, client) = memory_server();
    let events = record_changes(&mut server);
    let uri = "file:///C:/test.reds";
    queue_change(&client, uri, 2, json!([{ "text": "second" }]));
    queue_change(
        &client,
        uri,
        3,
        json!([{
            "range": { "start": { "line": 9, "character": 0 }, "end": { "line": 9, "character": 1 } },
            "text": "rejected"
        }]),
    );
    queue_change(&client, uri, 4, json!([{ "text": "fourth" }]));
    queue_shutdown(&client);

    server.run().unwrap();

    // The rejected version is logged but must not stop the batch, and the
    // URI still rebuilds exactly once with the last accepted contents.
    assert_eq!(*events.lock().unwrap(), ["change:fourth:Some(4)"]);
    let buffer = server.buffers.get(&uri.parse().unwrap()).unwrap();
    assert_eq!(buffer.contents().to_string(), "fourth");
    assert_eq!(buffer.version(), Some(4));
    receive_log(&client, lsp::MessageType::INFO);
    let error = receive_log(&client, lsp::MessageType::ERROR);
    assert!(error.contains("invalid range"), "{error}");
    receive_show_message(&client, lsp::MessageType::ERROR);
    receive_log(&client, lsp::MessageType::INFO);
    receive_response(&client, 99);
}

#[test]
fn queued_changes_flush_when_a_non_change_notification_arrives() {
    let (mut server, client) = memory_server();
    let events = record_changes(&mut server);
    let uri = "file:///C:/test.reds";
    queue_change(&client, uri, 2, json!([{ "text": "first" }]));
    queue_change(&client, uri, 3, json!([{ "text": "second" }]));
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidChangeConfiguration::METHOD.into(),
            json!({"settings": {}}),
        )))
        .unwrap();
    queue_change(&client, uri, 4, json!([{ "text": "third" }]));
    queue_shutdown(&client);

    server.run().unwrap();

    // Any queued notification is a barrier: the first two changes coalesce,
    // and the third rebuilds separately.
    assert_eq!(
        *events.lock().unwrap(),
        ["change:second:Some(3)", "files:0", "change:third:Some(4)"]
    );
}

#[test]
fn queued_changes_flush_on_disconnect() {
    let (mut server, client) = memory_server();
    let events = record_changes(&mut server);
    queue_change(
        &client,
        "file:///C:/test.reds",
        2,
        json!([{ "text": "final" }]),
    );
    // Keep the log receiver alive while disconnecting the incoming channel.
    drop(client.sender);
    server.run().unwrap();
    assert_eq!(*events.lock().unwrap(), ["change:final:Some(2)"]);
}

#[test]
fn initialization_logs_client_workspace_and_version() {
    let (server, client) = memory_server();
    let params = serde_json::from_value(json!({
        "capabilities": {},
        "clientInfo": { "name": "test-client", "version": "1.2" },
        "workspaceFolders": [{ "uri": "file:///C:/workspace", "name": "workspace" }],
        "initializationOptions": { "private": "DO_NOT_LOG" }
    }))
    .unwrap();
    log_initialization(&server.context, &params);
    let log = receive_log(&client, lsp::MessageType::INFO);
    for expected in [
        env!("CARGO_PKG_NAME"),
        env!("CARGO_PKG_VERSION"),
        "test-client",
        "1.2",
        "file:///C:/workspace",
    ] {
        assert!(log.contains(expected), "{log}");
    }
    assert!(!log.contains("DO_NOT_LOG"));
}

#[test]
fn hover_and_completion_logs_metadata_and_summary_only() {
    for (id, method, hover_contents, completion, expected) in [
        (
            0,
            lsp::request::HoverRequest::METHOD,
            None,
            json!([]),
            "hover=empty",
        ),
        (
            1,
            lsp::request::HoverRequest::METHOD,
            Some(json!({ "kind": "markdown", "value": "PRIVATE_HOVER" })),
            json!([]),
            "hover=nonempty",
        ),
        (
            2,
            lsp::request::Completion::METHOD,
            None,
            json!([{ "label": "PRIVATE_COMPLETION" }]),
            "completion_count=1",
        ),
        (
            3,
            lsp::request::Completion::METHOD,
            None,
            json!({ "isIncomplete": false, "items": [] }),
            "completion_count=0",
        ),
    ] {
        let (mut server, client) = memory_server();
        server.set_server(StubServer {
            hover: Some(
                hover_contents.map(|contents| {
                    serde_json::from_value(json!({ "contents": contents })).unwrap()
                }),
            ),
            completion: Some(serde_json::from_value(completion).unwrap()),
            ..Default::default()
        });
        send_request(
            &client,
            id,
            method,
            json!({
                "textDocument": { "uri": "file:///C:/test.reds" },
                "position": { "line": 0, "character": 3 },
                "context": { "triggerKind": 2, "triggerCharacter": "." },
                "private": "PRIVATE_PARAMS"
            }),
        );
        let handle = std::thread::spawn(move || server.run());
        let incoming = receive_log(&client, lsp::MessageType::INFO);
        for expected in [
            format!("id={id}"),
            format!("method={method}"),
            "uri=file:///C:/test.reds".into(),
            "line=Some(0)".into(),
            "character=Some(3)".into(),
        ] {
            assert!(incoming.contains(&expected), "{incoming}");
        }
        assert!(!incoming.contains("PRIVATE"));
        if method == lsp::request::Completion::METHOD {
            let context = receive_log(&client, lsp::MessageType::INFO);
            assert!(context.contains("trigger_kind=Some(2)"));
            assert!(context.contains("trigger_character=Some(\".\")"));
        }
        let summary = receive_log(&client, lsp::MessageType::INFO);
        for expected in [
            expected,
            "elapsed_ms=",
            &format!("id={id}"),
            &format!("method={method}"),
        ] {
            assert!(summary.contains(expected), "{summary}");
        }
        assert!(!summary.contains("PRIVATE"));
        let response = receive_response(&client, id);
        if id == 0 {
            assert_eq!(response.response_result.unwrap(), Value::Null);
        }
        assert!(client.receiver.try_recv().is_err());
        queue_shutdown(&client);
        handle.join().unwrap().unwrap();
    }
}

#[test]
fn cancellation_logs_request_id_without_an_unexpected_notification() {
    let (mut server, client) = memory_server();
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::Cancel::METHOD.into(),
            json!({ "id": 42 }),
        )))
        .unwrap();
    queue_shutdown(&client);
    server.run().unwrap();
    let log = receive_log(&client, lsp::MessageType::INFO);
    assert!(log.contains("Cancellation received id=42"), "{log}");
    receive_response(&client, 99);
    assert!(client.receiver.try_recv().is_err());
}

#[test]
fn document_logs_versions_and_ignored_changes_without_source() {
    let (mut server, client) = memory_server();
    server.set_server(StubServer {
        allow_document_changes: true,
        ..Default::default()
    });
    let uri = "file:///C:/document.reds";
    let cases = [
        (
            lsp::notification::DidOpenTextDocument::METHOD,
            json!({ "textDocument": { "uri": uri, "languageId": "redscript", "version": 3, "text": "PRIVATE_SOURCE" } }),
            "Document open",
        ),
        (
            lsp::notification::DidChangeTextDocument::METHOD,
            json!({ "textDocument": { "uri": uri, "version": 4 }, "contentChanges": [{ "text": "PRIVATE_CHANGE" }] }),
            "Document change",
        ),
        (
            lsp::notification::DidChangeTextDocument::METHOD,
            json!({ "textDocument": { "uri": uri, "version": 3 }, "contentChanges": [{ "text": "PRIVATE_STALE" }] }),
            "Document change ignored (stale)",
        ),
        (
            lsp::notification::DidChangeTextDocument::METHOD,
            json!({ "textDocument": { "uri": uri, "version": 4 }, "contentChanges": [{ "text": "PRIVATE_EQUAL" }] }),
            "Document change ignored (stale)",
        ),
        (
            lsp::notification::DidSaveTextDocument::METHOD,
            json!({ "textDocument": { "uri": uri }, "text": "PRIVATE_SAVE" }),
            "Document save",
        ),
        (
            lsp::notification::DidCloseTextDocument::METHOD,
            json!({ "textDocument": { "uri": uri } }),
            "Document close",
        ),
        (
            lsp::notification::DidChangeTextDocument::METHOD,
            json!({ "textDocument": { "uri": uri, "version": 5 }, "contentChanges": [{ "text": "PRIVATE_CLOSED" }] }),
            "Document change ignored (not open)",
        ),
    ];
    for (method, params, _) in &cases {
        client
            .sender
            .send(Message::Notification(lsp_server::Notification::new(
                (*method).into(),
                params.clone(),
            )))
            .unwrap();
    }
    queue_shutdown(&client);
    server.run().unwrap();

    for (_, params, expected) in &cases {
        let log = receive_log(&client, lsp::MessageType::INFO);
        assert!(log.starts_with(expected), "{log}");
        assert!(log.contains(uri));
        if let Some(version) = params
            .pointer("/textDocument/version")
            .and_then(Value::as_i64)
        {
            assert!(log.contains(&format!("version={version}")), "{log}");
        } else {
            assert!(log.contains("version=Some(4)"), "{log}");
        }
        if expected.ends_with("(stale)") {
            assert!(log.contains("current_version=Some(4)"));
        }
        assert!(!log.contains("PRIVATE"));
    }
    receive_response(&client, 99);
    assert!(server.buffers.get(&uri.parse().unwrap()).is_none());
    assert!(client.receiver.try_recv().is_err());
}

#[test]
fn non_file_notifications_are_ignored_without_errors_or_buffer_leaks() {
    let (mut server, client) = memory_server();
    let events = record_changes(&mut server);
    let uri = "untitled:Untitled-1";
    let cases = [
        (
            lsp::notification::DidOpenTextDocument::METHOD,
            json!({ "textDocument": { "uri": uri, "languageId": "redscript", "version": 1, "text": "func Test() {}" } }),
            "Document open ignored (non-file URI)",
        ),
        (
            lsp::notification::DidChangeTextDocument::METHOD,
            json!({ "textDocument": { "uri": uri, "version": 2 }, "contentChanges": [{ "text": "changed" }] }),
            "Document change ignored (non-file URI)",
        ),
        (
            lsp::notification::DidSaveTextDocument::METHOD,
            json!({ "textDocument": { "uri": uri } }),
            "Document save ignored (non-file URI)",
        ),
        (
            lsp::notification::DidCloseTextDocument::METHOD,
            json!({ "textDocument": { "uri": uri } }),
            "Document close ignored (non-file URI)",
        ),
    ];
    for (method, params, _) in &cases {
        client
            .sender
            .send(Message::Notification(lsp_server::Notification::new(
                (*method).into(),
                params.clone(),
            )))
            .unwrap();
    }
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidChangeWatchedFiles::METHOD.into(),
            json!({
                "changes": [
                    { "uri": "git:/repo/test.reds", "type": 2 },
                    { "uri": "file:///C:/watched.reds", "type": 2 }
                ]
            }),
        )))
        .unwrap();
    queue_shutdown(&client);
    server.run().unwrap();

    for (_, _, expected) in cases {
        let log = receive_log(&client, lsp::MessageType::INFO);
        assert!(log.starts_with(expected), "{log}");
        assert!(server.buffers.get(&uri.parse().unwrap()).is_none());
    }
    receive_response(&client, 99);
    assert_eq!(*events.lock().unwrap(), ["files:1"]);
    assert!(client.receiver.try_recv().is_err());
}

#[test]
fn invalid_incremental_change_logs_error_and_preserves_buffer() {
    let (mut server, client) = memory_server();
    let events = record_changes(&mut server);
    let uri = "file:///C:/test.reds";
    client
            .sender
            .send(Message::Notification(lsp_server::Notification::new(
                lsp::notification::DidChangeTextDocument::METHOD.into(),
                json!({
                    "textDocument": { "uri": uri, "version": 2 },
                    "contentChanges": [{
                        "range": { "start": { "line": 5, "character": 0 }, "end": { "line": 5, "character": 1 } },
                        "text": "broken"
                    }]
                }),
            )))
            .unwrap();
    queue_shutdown(&client);
    server.run().unwrap();
    let log = receive_log(&client, lsp::MessageType::ERROR);
    assert!(
        log.contains("Document change rejected (invalid range"),
        "{log}"
    );
    assert!(log.contains("reopen or save"), "{log}");
    let popup = receive_show_message(&client, lsp::MessageType::ERROR);
    assert!(
        popup.contains("Document change rejected (invalid range"),
        "{popup}"
    );
    assert!(popup.contains("reopen or save"), "{popup}");
    receive_response(&client, 99);
    assert!(events.lock().unwrap().is_empty());
    let buffer = server.buffers.get(&uri.parse().unwrap()).unwrap();
    assert_eq!(buffer.contents().to_string(), "é😀test");
    assert_eq!(buffer.version(), Some(1));
}

#[test]
fn requests_receive_exactly_one_response() {
    let (mut server, client) = memory_server();
    let location = |uri: &str, line, character| json!({ "textDocument": { "uri": uri }, "position": { "line": line, "character": character } });
    let cases = [
        (
            lsp::request::HoverRequest::METHOD,
            json!({}),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::Completion::METHOD,
            Value::Null,
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::GotoDefinition::METHOD,
            json!([]),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::WorkspaceSymbolRequest::METHOD,
            json!({ "query": 1 }),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::Formatting::METHOD,
            json!({}),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::CodeActionRequest::METHOD,
            json!({}),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::CodeActionResolveRequest::METHOD,
            json!({}),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::Shutdown::METHOD,
            json!({}),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::HoverRequest::METHOD,
            location("file:///C:/missing.reds", 0, 0),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::HoverRequest::METHOD,
            location("https://example.com/test.reds", 0, 0),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::HoverRequest::METHOD,
            location("file:///C:/test.reds", 9, 0),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::HoverRequest::METHOD,
            location("file:///C:/test.reds", 0, 2),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::Formatting::METHOD,
            json!({ "textDocument": { "uri": "file:///C:/missing.reds" }, "options": { "tabSize": 4, "insertSpaces": true } }),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::CodeActionRequest::METHOD,
            json!({ "textDocument": { "uri": "file:///C:/test.reds" }, "range": { "start": { "line": 9, "character": 0 }, "end": { "line": 9, "character": 1 } }, "context": { "diagnostics": [] } }),
            ErrorCode::InvalidParams,
        ),
        (
            lsp::request::CodeActionRequest::METHOD,
            json!({ "textDocument": { "uri": "file:///C:/test.reds" }, "range": { "start": { "line": 0, "character": 0 }, "end": { "line": 0, "character": 2 } }, "context": { "diagnostics": [] } }),
            ErrorCode::InvalidParams,
        ),
        ("unknown/method", Value::Null, ErrorCode::MethodNotFound),
        (
            lsp::request::HoverRequest::METHOD,
            location("file:///C:/test.reds", 0, 3),
            ErrorCode::InternalError,
        ),
    ];
    for (id, (method, params, _)) in cases.iter().enumerate() {
        send_request(&client, id as i32, method, params.clone());
    }
    let success_id = cases.len() as i32;
    send_request(
        &client,
        success_id,
        lsp::request::WorkspaceSymbolRequest::METHOD,
        json!({ "query": "" }),
    );
    send_request(
        &client,
        success_id + 1,
        lsp::request::Shutdown::METHOD,
        Value::Null,
    );
    send_exit(&client);
    server.run().unwrap();

    for (id, (method, _, code)) in cases.into_iter().enumerate() {
        if method == lsp::request::HoverRequest::METHOD
            || method == lsp::request::Completion::METHOD
        {
            receive_log(&client, lsp::MessageType::INFO);
            if method == lsp::request::Completion::METHOD {
                receive_log(&client, lsp::MessageType::INFO);
            }
        }
        let log = receive_log(&client, lsp::MessageType::ERROR);
        let error = receive_response(&client, id as i32)
            .response_result
            .unwrap_err();
        for expected in [
            format!("method={method}"),
            format!("id={id}"),
            format!("code={}", error.code),
            format!("message={}", error.message),
        ] {
            assert!(log.contains(&expected), "{log}");
        }
        assert_eq!(error.code, code as i32);
        assert!(!error.message.is_empty());
    }
    assert_eq!(
        receive_response(&client, success_id)
            .response_result
            .unwrap(),
        json!([])
    );
    assert_eq!(
        receive_response(&client, success_id + 1)
            .response_result
            .unwrap(),
        Value::Null
    );
    assert!(client.receiver.try_recv().is_err(), "duplicate response");
}

#[test]
fn shutdown_rejects_requests_and_ignores_notifications() {
    let (mut server, client) = memory_server();
    send_request(&client, 0, lsp::request::Shutdown::METHOD, Value::Null);
    for (id, method) in [
        lsp::request::Shutdown::METHOD,
        lsp::request::HoverRequest::METHOD,
        "unknown/method",
    ]
    .into_iter()
    .enumerate()
    {
        send_request(&client, id as i32 + 1, method, Value::Null);
    }
    for (method, params) in [
        (
            lsp::notification::DidOpenTextDocument::METHOD,
            json!({ "textDocument": { "uri": "file:///C:/ignored.reds", "languageId": "redscript", "version": 1, "text": "ignored" } }),
        ),
        (
            lsp::notification::DidChangeConfiguration::METHOD,
            json!({ "settings": {} }),
        ),
        (lsp::notification::DidSaveTextDocument::METHOD, Value::Null),
    ] {
        client
            .sender
            .send(Message::Notification(lsp_server::Notification::new(
                method.into(),
                params,
            )))
            .unwrap();
    }
    send_exit(&client);
    server.run().unwrap();
    assert_eq!(
        receive_response(&client, 0).response_result.unwrap(),
        Value::Null
    );
    for id in 1..=3 {
        if id == 2 {
            receive_log(&client, lsp::MessageType::INFO);
        }
        let log = receive_log(&client, lsp::MessageType::ERROR);
        assert!(log.contains(&format!("id={id}")));
        assert!(log.contains("code=-32600 message=Server is shut down"));
        assert_eq!(
            receive_response(&client, id)
                .response_result
                .unwrap_err()
                .code,
            ErrorCode::InvalidRequest as i32
        );
    }
    assert!(
        server
            .buffers
            .get(&"file:///C:/ignored.reds".parse().unwrap())
            .is_none()
    );
    assert!(client.receiver.try_recv().is_err());
}

#[test]
fn exit_without_shutdown_fails() {
    let (mut server, client) = memory_server();
    send_exit(&client);
    assert!(
        server
            .run()
            .unwrap_err()
            .to_string()
            .contains("before shutdown")
    );
    assert!(!server.shutdown);
    assert!(client.receiver.try_recv().is_err());
}

#[test]
fn shutdown_then_exit_returns_cleanly() {
    let (mut server, client) = memory_server();
    send_request(&client, 7, lsp::request::Shutdown::METHOD, Value::Null);
    send_exit(&client);
    server.run().unwrap();
    assert_eq!(
        receive_response(&client, 7).response_result.unwrap(),
        Value::Null
    );
    assert!(server.shutdown);
    assert!(client.receiver.try_recv().is_err());
}

#[test]
fn watch_roots_apply_after_intervening_document_state_changes() {
    let (mut server, client) = memory_server();
    server.dynamic_watch_files = true;
    // A root-changing command queued at `roots_rev = 1` stays current even
    // after intervening edits advance `state_rev`, which only governs
    // diagnostics and must not drop the watcher update.
    server.roots_rev = 1;
    server.state_rev = 7;
    server
        .handle_worker_event(
            WorkerEvent::WatchRoots {
                roots_rev: 1,
                roots: vec![PathBuf::from("C:/workspace")],
            },
            None,
        )
        .unwrap();
    let register = receive_request(&client);
    assert_eq!(register.id, RequestId::from("source-watchers".to_owned()));
    assert_eq!(
        register_watcher_globs(&register.params),
        [
            "C:/workspace/**/*.reds",
            "C:/workspace/**/*.[sS][cC][rR][iI][pP][tT]",
            "C:/workspace/.redscript",
        ]
    );

    // A superseded root update (a newer root-changing command was queued) is
    // dropped instead of clobbering the newer watchers.
    server.roots_rev = 2;
    server
        .handle_worker_event(
            WorkerEvent::WatchRoots {
                roots_rev: 1,
                roots: vec![PathBuf::from("C:/stale")],
            },
            None,
        )
        .unwrap();
    assert!(client.receiver.try_recv().is_err());
}

#[test]
fn dynamic_watcher_registration_tracks_workspace_folders() {
    let (mut server, client) = memory_server();
    server.dynamic_watch_files = true;
    server.set_server(StubServer {
        watch_roots: vec![PathBuf::from("C:/workspace")],
        ..Default::default()
    });
    // Mirrors `spawn`: registration happens before the protocol loop starts.
    server.update_watchers().unwrap();

    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::Initialized::METHOD.into(),
            Value::Null,
        )))
        .unwrap();
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidChangeWorkspaceFolders::METHOD.into(),
            json!({"event": {
                "added": [{"uri": "file:///C:/other", "name": "other"}],
                "removed": [{"uri": "file:///C:/workspace", "name": "workspace"}],
            }}),
        )))
        .unwrap();
    // Acknowledging the registration must not re-register unchanged roots.
    client
        .sender
        .send(Message::Response(Response {
            id: RequestId::from("source-watchers".to_owned()),
            response_result: Ok(Value::Null),
        }))
        .unwrap();
    queue_shutdown(&client);
    server.run().unwrap();

    let mut requests = Vec::new();
    for message in client.receiver.try_iter() {
        match message {
            Message::Request(request) => requests.push(request),
            Message::Response(response) => assert_eq!(response.id, RequestId::from(99)),
            other => panic!("unexpected message: {other:?}"),
        }
    }
    assert_eq!(requests.len(), 3, "{requests:?}");

    let register = &requests[0];
    assert_eq!(register.id, RequestId::from("source-watchers".to_owned()));
    assert_eq!(register.method, lsp::request::RegisterCapability::METHOD);
    assert_eq!(register.params["registrations"][0]["id"], "source-watchers");
    assert_eq!(
        register.params["registrations"][0]["method"],
        lsp::notification::DidChangeWatchedFiles::METHOD
    );
    assert_eq!(
        register_watcher_globs(&register.params),
        [
            "C:/workspace/**/*.reds",
            "C:/workspace/**/*.[sS][cC][rR][iI][pP][tT]",
            "C:/workspace/.redscript",
        ]
    );

    let unregister = &requests[1];
    assert_eq!(
        unregister.id,
        RequestId::from("remove-source-watchers".to_owned())
    );
    assert_eq!(
        unregister.method,
        lsp::request::UnregisterCapability::METHOD
    );
    assert_eq!(
        unregister.params["unregisterations"][0]["id"],
        "source-watchers"
    );
    assert_eq!(
        unregister.params["unregisterations"][0]["method"],
        lsp::notification::DidChangeWatchedFiles::METHOD
    );

    let register = &requests[2];
    assert_eq!(register.id, RequestId::from("source-watchers".to_owned()));
    assert_eq!(
        register_watcher_globs(&register.params),
        [
            "C:/other/**/*.reds",
            "C:/other/**/*.[sS][cC][rR][iI][pP][tT]",
            "C:/other/.redscript",
        ]
    );
}

#[test]
fn watcher_registration_is_skipped_without_dynamic_registration() {
    let (mut server, client) = memory_server();
    assert!(!server.dynamic_watch_files);
    server.set_server(StubServer {
        watch_roots: vec![PathBuf::from("C:/workspace")],
        ..Default::default()
    });
    server.update_watchers().unwrap();
    for (method, params) in [
        (lsp::notification::Initialized::METHOD, Value::Null),
        (
            lsp::notification::DidChangeWorkspaceFolders::METHOD,
            json!({"event": {
                "added": [{"uri": "file:///C:/other", "name": "other"}],
                "removed": [{"uri": "file:///C:/workspace", "name": "workspace"}],
            }}),
        ),
    ] {
        client
            .sender
            .send(Message::Notification(lsp_server::Notification::new(
                method.into(),
                params,
            )))
            .unwrap();
    }
    queue_shutdown(&client);
    server.run().unwrap();
    let messages: Vec<_> = client.receiver.try_iter().collect();
    assert!(
        messages
            .iter()
            .all(|message| !matches!(message, Message::Request(_))),
        "{messages:?}"
    );
}

#[test]
fn disconnected_receiver_stops() {
    let (sender, receiver) = crossbeam_channel::bounded(1);
    let thread = std::thread::spawn(move || {
        let (mut server, client) = memory_server();
        drop(client);
        sender.send(server.run()).unwrap();
    });
    receiver
        .recv_timeout(Duration::from_secs(2))
        .unwrap()
        .unwrap();
    thread.join().unwrap();
}

/// A stub whose `hover` and `check` block until released, so tests can drive
/// the protocol loop while the worker is busy.
struct BlockingStubServer {
    entered: Arc<Barrier>,
    release: Arc<Barrier>,
    events: Arc<Mutex<Vec<String>>>,
    check_batch: Option<DiagnosticBatch>,
}

impl LanguageServer for BlockingStubServer {
    fn watch_roots(&self) -> Vec<PathBuf> {
        Vec::new()
    }

    fn document_changed(
        &mut self,
        _path: PathBuf,
        _buffer: Option<&Buffer>,
        _ctx: &LspContext,
    ) -> anyhow::Result<()> {
        self.events.lock().unwrap().push("change".into());
        Ok(())
    }

    fn documents_changed(
        &mut self,
        documents: &[(PathBuf, Option<&Buffer>)],
        _ctx: &LspContext,
    ) -> anyhow::Result<()> {
        self.events
            .lock()
            .unwrap()
            .push(format!("batch:{}", documents.len()));
        Ok(())
    }

    fn files_changed(&mut self, _paths: Vec<PathBuf>, _ctx: &LspContext) -> anyhow::Result<()> {
        Ok(())
    }

    fn check(
        &mut self,
        path: PathBuf,
        ctx: &LspContext,
    ) -> anyhow::Result<Option<DiagnosticBatch>> {
        self.check_cancellable(path, ctx, &|| false)
    }

    fn check_cancellable(
        &mut self,
        _path: PathBuf,
        _ctx: &LspContext,
        should_abort: &(dyn Fn() -> bool + Sync),
    ) -> anyhow::Result<Option<DiagnosticBatch>> {
        self.events.lock().unwrap().push("check:start".into());
        self.entered.wait();
        self.release.wait();
        if should_abort() {
            self.events.lock().unwrap().push("check:aborted".into());
            return Ok(None);
        }
        self.events.lock().unwrap().push("check:end".into());
        Ok(self.check_batch.clone())
    }

    fn change_workspace_folders(
        &mut self,
        _added: Vec<PathBuf>,
        _removed: Vec<PathBuf>,
        _ctx: &LspContext,
    ) -> anyhow::Result<()> {
        Ok(())
    }

    fn hover(
        &self,
        _loc: CodeLocation<'_>,
        _ctx: &LspContext,
    ) -> anyhow::Result<Option<lsp::Hover>> {
        self.events.lock().unwrap().push("hover:start".into());
        self.entered.wait();
        self.release.wait();
        self.events.lock().unwrap().push("hover:end".into());
        Ok(None)
    }

    fn completion(
        &self,
        _loc: CodeLocation<'_>,
        _ctx: &LspContext,
    ) -> anyhow::Result<Arc<lsp::CompletionResponse>> {
        Ok(Arc::new(lsp::CompletionResponse::Array(Vec::new())))
    }

    fn goto_definition(
        &self,
        _loc: CodeLocation<'_>,
        _ctx: &LspContext,
    ) -> anyhow::Result<lsp::GotoDefinitionResponse> {
        Ok(lsp::GotoDefinitionResponse::Array(Vec::new()))
    }

    fn document_symbols(
        &self,
        _doc: Document<'_>,
        _ctx: &LspContext,
    ) -> anyhow::Result<lsp::DocumentSymbolResponse> {
        Ok(lsp::DocumentSymbolResponse::Nested(Vec::new()))
    }

    fn workspace_symbol(
        &self,
        _query: &str,
        _ctx: &LspContext,
    ) -> anyhow::Result<lsp::WorkspaceSymbolResponse> {
        Ok(lsp::WorkspaceSymbolResponse::Nested(Vec::new()))
    }

    fn format(
        &self,
        _doc: Document<'_>,
        _tab_size: u16,
        _ctx: &LspContext,
    ) -> anyhow::Result<Vec<lsp::TextEdit>> {
        Ok(Vec::new())
    }

    fn code_action(
        &self,
        _path: PathBuf,
        _span: Range<u32>,
        _context: lsp::CodeActionContext,
        _ctx: &LspContext,
    ) -> anyhow::Result<Vec<lsp::CodeActionOrCommand>> {
        Ok(Vec::new())
    }

    fn code_action_resolve(
        &self,
        _action: lsp::CodeAction,
        _ctx: &LspContext,
    ) -> anyhow::Result<lsp::CodeAction> {
        bail!("no code actions")
    }
}

fn blocking_server(
    server: &mut LspServer<'static>,
    check_batch: Option<DiagnosticBatch>,
) -> (Arc<Barrier>, Arc<Barrier>, Arc<Mutex<Vec<String>>>) {
    let entered = Arc::new(Barrier::new(2));
    let release = Arc::new(Barrier::new(2));
    let events = Arc::new(Mutex::new(Vec::new()));
    server.set_server(BlockingStubServer {
        entered: entered.clone(),
        release: release.clone(),
        events: events.clone(),
        check_batch,
    });
    (entered, release, events)
}

fn publish_notifications(
    receiver: &crossbeam_channel::Receiver<Message>,
) -> Vec<lsp::PublishDiagnosticsParams> {
    receiver
        .try_iter()
        .filter_map(|message| {
            let Message::Notification(notification) = message else {
                return None;
            };
            (notification.method == "textDocument/publishDiagnostics")
                .then(|| serde_json::from_value(notification.params).unwrap())
        })
        .collect()
}

#[test]
fn protocol_loop_cancels_in_flight_requests_without_blocking() {
    let (mut server, client) = memory_server();
    let (entered, release, events) = blocking_server(&mut server, None);

    let uri = "file:///C:/test.reds";
    send_request(
        &client,
        1,
        lsp::request::HoverRequest::METHOD,
        json!({ "textDocument": { "uri": uri }, "position": { "line": 0, "character": 3 } }),
    );
    let handle = std::thread::spawn(move || server.run());

    // The worker is now blocked inside `hover`; the protocol thread must
    // still answer a cancellation without waiting for it.
    entered.wait();
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::Cancel::METHOD.into(),
            json!({ "id": 1 }),
        )))
        .unwrap();
    let response = receive_response(&client, 1);
    assert_eq!(
        response.response_result.unwrap_err().code,
        ErrorCode::RequestCanceled as i32
    );

    // Let the worker finish; its late result must be dropped, not sent twice.
    release.wait();
    queue_shutdown(&client);
    handle.join().unwrap().unwrap();
    receive_response(&client, 99);
    assert_eq!(*events.lock().unwrap(), ["hover:start", "hover:end"]);
    assert!(client.receiver.try_recv().is_err());
}

#[test]
fn stale_diagnostic_publication_is_rejected() {
    let (mut server, client) = memory_server();
    let path = PathBuf::from("C:/test.reds");
    let batch = DiagnosticBatch {
        compiler: BTreeMap::from([(
            path.clone(),
            vec![lsp::Diagnostic {
                range: lsp::Range::default(),
                message: "stale".into(),
                ..Default::default()
            }],
        )]),
        read_diagnostics: BTreeMap::new(),
        config_diagnostics: BTreeMap::new(),
        versions: HashMap::new(),
    };
    let (entered, release, _events) = blocking_server(&mut server, Some(batch));

    let uri = "file:///C:/test.reds";
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidSaveTextDocument::METHOD.into(),
            json!({ "textDocument": { "uri": uri } }),
        )))
        .unwrap();
    let handle = std::thread::spawn(move || server.run());

    // The check is in flight; supersede it with an edit before it publishes.
    entered.wait();
    queue_change(&client, uri, 2, json!([{ "text": "new" }]));
    // The protocol thread handles messages in order, so once it logs this
    // unknown cancellation the edit above has already advanced the state.
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::Cancel::METHOD.into(),
            json!({ "id": 999 }),
        )))
        .unwrap();
    loop {
        let log = receive_log(&client, lsp::MessageType::INFO);
        if log.contains("Cancellation received id=") {
            break;
        }
    }
    release.wait();
    queue_shutdown(&client);
    handle.join().unwrap().unwrap();
    receive_response(&client, 99);

    // The batch computed for the superseded revision never reached the client.
    assert!(publish_notifications(&client.receiver).is_empty());
    assert!(client.receiver.try_recv().is_err());
}

#[test]
fn startup_diagnostics_are_computed_off_the_protocol_loop() {
    let (mut server, client) = memory_server();
    server.startup_pending = true;
    let path = PathBuf::from("C:/test.reds");
    server.set_server(StubServer {
        startup_batch: Some(DiagnosticBatch {
            compiler: BTreeMap::from([(
                path.clone(),
                vec![lsp::Diagnostic {
                    range: lsp::Range::default(),
                    message: "startup".into(),
                    ..Default::default()
                }],
            )]),
            read_diagnostics: BTreeMap::new(),
            config_diagnostics: BTreeMap::new(),
            versions: HashMap::from([(path.clone(), 1)]),
        }),
        ..Default::default()
    });

    // Shutdown is queued before the loop starts, so the startup batch is
    // drained and published while handling the shutdown barrier.
    queue_shutdown(&client);
    server.run().unwrap();

    let messages: Vec<Message> = client.receiver.try_iter().collect();
    let published: Vec<lsp::PublishDiagnosticsParams> = messages
        .iter()
        .filter_map(|message| {
            let Message::Notification(notification) = message else {
                return None;
            };
            (notification.method == "textDocument/publishDiagnostics")
                .then(|| serde_json::from_value(notification.params.clone()).unwrap())
        })
        .collect();
    assert_eq!(published.len(), 1);
    assert_eq!(published[0].uri, uri_from_path(&path).unwrap());
    assert_eq!(published[0].version, Some(1));
    assert_eq!(published[0].diagnostics[0].message, "startup");
    assert!(messages.iter().any(
            |message| matches!(message, Message::Response(response) if response.id == RequestId::from(99))
        ));
}

#[test]
fn startup_diagnostics_retry_after_launch_time_open() {
    let (mut server, client) = memory_server();
    server.startup_pending = true;
    let path = PathBuf::from("C:/test.reds");
    let batch = DiagnosticBatch {
        compiler: BTreeMap::from([(
            path.clone(),
            vec![lsp::Diagnostic {
                range: lsp::Range::default(),
                message: "startup".into(),
                ..Default::default()
            }],
        )]),
        read_diagnostics: BTreeMap::new(),
        config_diagnostics: BTreeMap::new(),
        versions: HashMap::from([(path.clone(), 1)]),
    };
    let entered = Arc::new(Barrier::new(2));
    let release = Arc::new(Barrier::new(2));
    let events = Arc::new(Mutex::new(Vec::new()));
    server.set_server(StubServer {
        startup_batch: Some(batch),
        startup_entered: Some(entered.clone()),
        startup_release: Some(release.clone()),
        abort_startup: true,
        allow_document_changes: true,
        events: Some(events.clone()),
        ..Default::default()
    });

    let handle = std::thread::spawn(move || server.run());
    // The worker is computing the initial batch; supersede it with a
    // launch-time open, which is not an edit.
    entered.wait();
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidOpenTextDocument::METHOD.into(),
            json!({
                "textDocument": {
                    "uri": "file:///C:/test.reds",
                    "languageId": "redscript",
                    "version": 1,
                    "text": "test"
                }
            }),
        )))
        .unwrap();
    loop {
        let log = receive_log(&client, lsp::MessageType::INFO);
        if log.contains("Document open") {
            break;
        }
    }
    release.wait();
    // Wait until the aborted attempt has been observed and a retry queued.
    loop {
        let log = receive_log(&client, lsp::MessageType::INFO);
        if log.contains("Diagnostic computation aborted") {
            break;
        }
    }
    queue_shutdown(&client);
    handle.join().unwrap().unwrap();

    let published = publish_notifications(&client.receiver);
    assert_eq!(published.len(), 1, "{published:?}");
    assert_eq!(published[0].uri, uri_from_path(&path).unwrap());
    assert_eq!(published[0].diagnostics[0].message, "startup");
    assert_eq!(
        events
            .lock()
            .unwrap()
            .iter()
            .filter(|event| *event == "startup")
            .count(),
        2,
        "the aborted initial computation must be retried once"
    );
}

#[test]
fn worker_coalesces_queued_document_changes() {
    let (mut server, client) = memory_server();
    let (entered, release, events) = blocking_server(&mut server, None);
    let uri = "file:///C:/test.reds";
    send_request(
        &client,
        1,
        lsp::request::HoverRequest::METHOD,
        json!({ "textDocument": { "uri": uri }, "position": { "line": 0, "character": 3 } }),
    );
    let handle = std::thread::spawn(move || server.run());

    // Keep the worker busy while two change batches are enqueued. The
    // cancellations in between stop the protocol thread from merging them,
    // so the worker itself has to coalesce them.
    entered.wait();
    queue_change(&client, uri, 2, json!([{ "text": "one" }]));
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::Cancel::METHOD.into(),
            json!({ "id": 999 }),
        )))
        .unwrap();
    queue_change(&client, uri, 3, json!([{ "text": "two" }]));
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::Cancel::METHOD.into(),
            json!({ "id": 998 }),
        )))
        .unwrap();
    loop {
        let log = receive_log(&client, lsp::MessageType::INFO);
        if log.contains("Cancellation received id=998") {
            break;
        }
    }
    release.wait();
    queue_shutdown(&client);
    handle.join().unwrap().unwrap();
    receive_response(&client, 1);
    receive_response(&client, 99);

    let events = events.lock().unwrap();
    assert_eq!(
        events
            .iter()
            .filter(|event| event.starts_with("batch:"))
            .count(),
        1,
        "queued changes must produce a single rebuild: {events:?}"
    );
    // Both queued batches target the same document, so only its newest
    // buffer may reach the server.
    assert!(events.iter().any(|event| event == "batch:1"), "{events:?}");
}

#[test]
fn worker_runs_a_queued_request_before_background_diagnostics() {
    let (cmd_tx, cmd_rx) = crossbeam_channel::unbounded();
    let (event_tx, _event_rx) = crossbeam_channel::unbounded();
    let events = Arc::new(Mutex::new(Vec::new()));
    let entered = Arc::new(Barrier::new(2));
    let release = Arc::new(Barrier::new(2));
    let server = Box::new(StubServer {
        events: Some(events.clone()),
        startup_entered: Some(entered.clone()),
        startup_release: Some(release.clone()),
        ..Default::default()
    });
    let (sender, _receiver) = crossbeam_channel::unbounded();
    let handle = std::thread::spawn(move || {
        worker_main(
            server,
            LspContext::new(sender),
            cmd_rx,
            event_tx,
            Arc::new(AtomicU64::new(0)),
            Arc::new(AtomicU64::new(0)),
            false,
        );
    });

    // The first diagnostics blocks the worker; a newer diagnostics and an
    // interactive request queue up behind it.
    cmd_tx
        .send(WorkerCmd::StartupDiagnostics {
            state_rev: 0,
            diag_rev: 0,
        })
        .unwrap();
    entered.wait();
    cmd_tx
        .send(WorkerCmd::StartupDiagnostics {
            state_rev: 0,
            diag_rev: 0,
        })
        .unwrap();
    cmd_tx
        .send(WorkerCmd::Request {
            id: RequestId::from("1".to_owned()),
            method: lsp::request::DocumentSymbolRequest::METHOD.to_owned(),
            request: Box::new(WorkerRequest::DocumentSymbols(OwnedDocument {
                path: PathBuf::from("C:/test.reds"),
                buffer: Buffer::new(String::new()),
            })),
            started: Instant::now(),
            cancel: CancelToken::default(),
        })
        .unwrap();
    release.wait();
    let (ack, ack_rx) = crossbeam_channel::unbounded();
    cmd_tx.send(WorkerCmd::Flush(ack)).unwrap();
    ack_rx.recv_timeout(Duration::from_secs(10)).unwrap();
    drop(cmd_tx);
    handle.join().unwrap();

    let events = events.lock().unwrap();
    let request = events
        .iter()
        .position(|event| event.starts_with("document_symbols:"))
        .unwrap_or_else(|| panic!("the request must run: {events:?}"));
    let last_startup = events
        .iter()
        .rposition(|event| event == "startup")
        .expect("both diagnostics run");
    assert!(
        request < last_startup,
        "a queued request must run before the later diagnostics: {events:?}"
    );
}

#[test]
fn queued_cancelled_request_is_skipped_by_worker() {
    let (mut server, client) = memory_server();
    let (entered, release, events) = blocking_server(&mut server, None);
    let uri = "file:///C:/test.reds";
    send_request(
        &client,
        1,
        lsp::request::HoverRequest::METHOD,
        json!({ "textDocument": { "uri": uri }, "position": { "line": 0, "character": 3 } }),
    );
    let handle = std::thread::spawn(move || server.run());

    entered.wait();
    send_request(
        &client,
        2,
        lsp::request::HoverRequest::METHOD,
        json!({ "textDocument": { "uri": uri }, "position": { "line": 0, "character": 3 } }),
    );
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::Cancel::METHOD.into(),
            json!({ "id": 2 }),
        )))
        .unwrap();
    loop {
        let log = receive_log(&client, lsp::MessageType::INFO);
        if log.contains("Request cancelled id=2") {
            break;
        }
    }
    release.wait();
    queue_shutdown(&client);
    handle.join().unwrap().unwrap();

    let responses: Vec<Response> = client
        .receiver
        .try_iter()
        .filter_map(|message| match message {
            Message::Response(response) => Some(response),
            _ => None,
        })
        .collect();
    let cancelled = responses
        .iter()
        .find(|response| response.id == RequestId::from(2))
        .expect("cancelled request response");
    assert_eq!(
        cancelled.response_result.as_ref().unwrap_err().code,
        ErrorCode::RequestCanceled as i32
    );
    assert!(
        responses
            .iter()
            .any(|response| response.id == RequestId::from(1) && response.response_result.is_ok())
    );
    // The cancelled queued request never reached the handler.
    assert_eq!(*events.lock().unwrap(), ["hover:start", "hover:end"]);
}

#[test]
fn superseded_checks_abort_before_recomputing() {
    let (mut server, client) = memory_server();
    let path = PathBuf::from("C:/test.reds");
    let batch = DiagnosticBatch {
        compiler: BTreeMap::from([(
            path.clone(),
            vec![lsp::Diagnostic {
                range: lsp::Range::default(),
                message: "saved".into(),
                ..Default::default()
            }],
        )]),
        read_diagnostics: BTreeMap::new(),
        config_diagnostics: BTreeMap::new(),
        versions: HashMap::from([(path.clone(), 1)]),
    };
    let (entered, release, events) = blocking_server(&mut server, Some(batch));
    let uri = "file:///C:/test.reds";
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidSaveTextDocument::METHOD.into(),
            json!({ "textDocument": { "uri": uri } }),
        )))
        .unwrap();
    let handle = std::thread::spawn(move || server.run());

    // The first check is blocked; a second save supersedes it.
    entered.wait();
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidSaveTextDocument::METHOD.into(),
            json!({ "textDocument": { "uri": uri } }),
        )))
        .unwrap();
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::Cancel::METHOD.into(),
            json!({ "id": 999 }),
        )))
        .unwrap();
    loop {
        let log = receive_log(&client, lsp::MessageType::INFO);
        if log.contains("Cancellation received id=999") {
            break;
        }
    }
    release.wait();
    // Let the superseded check finish, then serve the latest save.
    entered.wait();
    release.wait();
    queue_shutdown(&client);
    handle.join().unwrap().unwrap();

    let events = events.lock().unwrap();
    assert_eq!(
        events
            .iter()
            .filter(|event| *event == "check:aborted")
            .count(),
        1,
        "{events:?}"
    );
    assert_eq!(
        events.iter().filter(|event| *event == "check:end").count(),
        1,
        "{events:?}"
    );
    let published = publish_notifications(&client.receiver);
    assert_eq!(published.len(), 1, "{published:?}");
    assert_eq!(published[0].diagnostics[0].message, "saved");
}

#[test]
fn save_check_superseded_by_watcher_event_is_retried() {
    let (mut server, client) = memory_server();
    let path = PathBuf::from("C:/test.reds");
    let batch = DiagnosticBatch {
        compiler: BTreeMap::from([(
            path.clone(),
            vec![lsp::Diagnostic {
                range: lsp::Range::default(),
                message: "retried".into(),
                ..Default::default()
            }],
        )]),
        read_diagnostics: BTreeMap::new(),
        config_diagnostics: BTreeMap::new(),
        versions: HashMap::from([(path.clone(), 1)]),
    };
    let (entered, release, events) = blocking_server(&mut server, Some(batch));
    let uri = "file:///C:/test.reds";
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidSaveTextDocument::METHOD.into(),
            json!({ "textDocument": { "uri": uri } }),
        )))
        .unwrap();
    let handle = std::thread::spawn(move || server.run());

    // The save check is in flight; a `.redscript` watcher event bumps
    // `state_rev` without touching `diag_rev`, so it must be retried.
    entered.wait();
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidChangeWatchedFiles::METHOD.into(),
            json!({ "changes": [{ "uri": "file:///C:/ws/.redscript", "type": 2 }] }),
        )))
        .unwrap();
    // The protocol thread handles messages in order, so once it logs this
    // unknown cancellation the watcher event above has advanced the state.
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::Cancel::METHOD.into(),
            json!({ "id": 999 }),
        )))
        .unwrap();
    loop {
        let log = receive_log(&client, lsp::MessageType::INFO);
        if log.contains("Cancellation received id=999") {
            break;
        }
    }
    release.wait();
    // The superseded batch is rejected, then retried at the new revision.
    entered.wait();
    release.wait();
    queue_shutdown(&client);
    handle.join().unwrap().unwrap();

    let events = events.lock().unwrap();
    assert_eq!(
        events.iter().filter(|event| *event == "check:end").count(),
        2,
        "{events:?}"
    );
    let published = publish_notifications(&client.receiver);
    assert_eq!(published.len(), 1, "{published:?}");
    assert_eq!(published[0].diagnostics[0].message, "retried");
}

#[test]
fn watcher_events_for_open_sources_are_ignored_but_config_and_deletes_are_kept() {
    let (mut server, client) = memory_server();
    let events = record_changes(&mut server);
    let open = "file:///C:/test.reds";
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidChangeWatchedFiles::METHOD.into(),
            json!({ "changes": [
                // Open source files already override on-disk content.
                { "uri": open, "type": 2 },
                { "uri": open, "type": 1 },
                // A closed source file, the workspace config, and a
                // deletion of an open file all still refresh the workspace.
                { "uri": "file:///C:/closed.reds", "type": 2 },
                { "uri": "file:///C:/ws/.redscript", "type": 2 },
                { "uri": open, "type": 3 },
            ]}),
        )))
        .unwrap();
    queue_shutdown(&client);
    server.run().unwrap();
    assert_eq!(*events.lock().unwrap(), ["files:3"]);
}

#[test]
fn end_to_end_protocol_serves_real_analysis() {
    use redscript_compiler_api::ScriptBundle;

    let temp = tempfile::tempdir().unwrap();
    let cache = temp.path().join("cache.bin");
    std::fs::write(
        &cache,
        ScriptBundle::default().into_writeable().to_bytes().unwrap(),
    )
    .unwrap();
    let hover_text = "public class E2E {\n    public let value: Int32;\n}\n\npublic func Make() -> E2E {\n    return new E2E();\n}\n";
    let hover_path = temp.path().join("hover.reds");
    std::fs::write(&hover_path, hover_text).unwrap();
    let completion_text = "public func Use() {\n    let e = new E2E();\n    e.;\n}\n";
    let completion_path = temp.path().join("completion.reds");
    std::fs::write(&completion_path, completion_text).unwrap();
    let broken_path = temp.path().join("broken.reds");
    std::fs::write(&broken_path, "public class {").unwrap();

    let real = crate::ls::RedscriptLanguageServer::new(&cache, [temp.path()]).unwrap();
    let (mut server, client) = LspServer::for_test(Box::new(real), Buffers::default(), false);
    let handle = std::thread::spawn(move || server.run());

    let open = |path: &Path, text: &str| {
        let uri = uri_from_path(path).unwrap();
        client
            .sender
            .send(Message::Notification(lsp_server::Notification::new(
                lsp::notification::DidOpenTextDocument::METHOD.into(),
                json!({
                    "textDocument": {
                        "uri": uri.as_str(),
                        "languageId": "redscript",
                        "version": 1,
                        "text": text,
                    }
                }),
            )))
            .unwrap();
        uri
    };
    let hover_uri = open(&hover_path, hover_text);
    let completion_uri = open(&completion_path, completion_text);
    let broken_uri = open(&broken_path, "public class {");

    let offset = hover_text.find("-> E2E").unwrap() + 4;
    let position = crate::positions::position(hover_text, offset as u32).unwrap();
    send_request(
        &client,
        1,
        lsp::request::HoverRequest::METHOD,
        json!({ "textDocument": { "uri": hover_uri.as_str() }, "position": position }),
    );
    let hover = receive_response(&client, 1).response_result.unwrap();
    assert!(
        hover["contents"]["value"]
            .as_str()
            .is_some_and(|value| value.contains("E2E")),
        "{hover}"
    );

    let offset = completion_text.rfind("e.;").unwrap() + 2;
    let position = crate::positions::position(completion_text, offset as u32).unwrap();
    send_request(
        &client,
        2,
        lsp::request::Completion::METHOD,
        json!({ "textDocument": { "uri": completion_uri.as_str() }, "position": position }),
    );
    let completion = receive_response(&client, 2).response_result.unwrap();
    let items = completion.as_array().expect("completion array");
    assert!(
        items.iter().any(|item| item["label"] == "value"),
        "{completion}"
    );

    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidSaveTextDocument::METHOD.into(),
            json!({ "textDocument": { "uri": broken_uri.as_str() } }),
        )))
        .unwrap();
    // Saving writes the file to disk, so a client with dynamic watcher
    // registration also sends a watched-file event for the same open file
    // while the save check is in flight. It must not suppress the batch.
    client
        .sender
        .send(Message::Notification(lsp_server::Notification::new(
            lsp::notification::DidChangeWatchedFiles::METHOD.into(),
            json!({ "changes": [{ "uri": broken_uri.as_str(), "type": 2 }] }),
        )))
        .unwrap();
    let published = loop {
        match client
            .receiver
            .recv_timeout(Duration::from_secs(5))
            .unwrap()
        {
            Message::Notification(notification)
                if notification.method == lsp::notification::PublishDiagnostics::METHOD =>
            {
                let params: lsp::PublishDiagnosticsParams =
                    serde_json::from_value(notification.params).unwrap();
                if params.uri == broken_uri {
                    break params;
                }
            }
            Message::Notification(_) => {}
            message => panic!("expected diagnostics, got {message:?}"),
        }
    };
    assert!(!published.diagnostics.is_empty(), "{published:?}");

    queue_shutdown(&client);
    handle.join().unwrap().unwrap();
}

#[test]
fn save_resynchronizes_a_desynced_buffer() {
    use redscript_compiler_api::ScriptBundle;

    let temp = tempfile::tempdir().unwrap();
    let cache = temp.path().join("cache.bin");
    std::fs::write(
        &cache,
        ScriptBundle::default().into_writeable().to_bytes().unwrap(),
    )
    .unwrap();
    // A standalone file: it is not part of the (empty) startup workspace, so
    // the only diagnostics publication comes from the save-triggered check.
    let external = tempfile::tempdir().unwrap();
    let path = external.path().join("solo.reds");
    std::fs::write(&path, "public class Solo {").unwrap();
    let uri = uri_from_path(&path).unwrap();

    let real = crate::ls::RedscriptLanguageServer::new(&cache, [temp.path()]).unwrap();
    let (mut server, client) = LspServer::for_test(Box::new(real), Buffers::default(), false);
    let handle = std::thread::spawn(move || server.run());

    let notify = |method: &str, params: Value| {
        client
            .sender
            .send(Message::Notification(lsp_server::Notification::new(
                method.into(),
                params,
            )))
            .unwrap();
    };
    let wait_for_diagnostics = || -> lsp::PublishDiagnosticsParams {
        loop {
            match client
                .receiver
                .recv_timeout(Duration::from_secs(5))
                .unwrap()
            {
                Message::Notification(notification)
                    if notification.method == lsp::notification::PublishDiagnostics::METHOD =>
                {
                    let params: lsp::PublishDiagnosticsParams =
                        serde_json::from_value(notification.params).unwrap();
                    if params.uri == uri {
                        return params;
                    }
                }
                Message::Notification(_) => {}
                message => panic!("expected diagnostics, got {message:?}"),
            }
        }
    };

    notify(
        lsp::notification::DidOpenTextDocument::METHOD,
        json!({
            "textDocument": {
                "uri": uri.as_str(),
                "languageId": "redscript",
                "version": 1,
                "text": "public class Solo {",
            }
        }),
    );
    // Save the broken contents so the client has a diagnostic to clear.
    notify(
        lsp::notification::DidSaveTextDocument::METHOD,
        json!({ "textDocument": { "uri": uri.as_str() } }),
    );
    assert!(!wait_for_diagnostics().diagnostics.is_empty());

    // Reject an out-of-range incremental change: the buffer becomes desynced
    // while its stale (syntactically broken) contents stay active.
    notify(
        lsp::notification::DidChangeTextDocument::METHOD,
        json!({
            "textDocument": { "uri": uri.as_str(), "version": 2 },
            "contentChanges": [{
                "range": {
                    "start": {"line": 99, "character": 0},
                    "end": {"line": 99, "character": 1}
                },
                "text": "x"
            }]
        }),
    );

    // The user fixes the file on disk and saves; the desynced buffer must be
    // reloaded so the stale error is cleared.
    std::fs::write(&path, "public class Solo {}").unwrap();
    notify(
        lsp::notification::DidSaveTextDocument::METHOD,
        json!({ "textDocument": { "uri": uri.as_str() } }),
    );
    assert!(
        wait_for_diagnostics().diagnostics.is_empty(),
        "save must resynchronize the buffer from disk"
    );

    queue_shutdown(&client);
    handle.join().unwrap().unwrap();
}
