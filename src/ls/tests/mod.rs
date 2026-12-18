use redscript_compiler_api::{
    DiagnosticReporter, LowerError, ScriptBundle, SourceMapExt, TypeInterner, ir,
};

use super::*;
use crate::code_actions::FixKind;
use crate::test_support::{canonical_tempdir, drain_diagnostics, drain_logs, test_context};

fn tempdir() -> tempfile::TempDir {
    canonical_tempdir()
}

fn fixture() -> (
    tempfile::TempDir,
    RedscriptLanguageServer,
    LspContext,
    crossbeam_channel::Receiver<lsp_server::Message>,
) {
    let temp = tempdir();
    let cache = temp.path().join("cache.bin");
    fs::write(
        &cache,
        ScriptBundle::default().into_writeable().to_bytes().unwrap(),
    )
    .unwrap();
    let server = RedscriptLanguageServer::new(&cache, [temp.path()]).unwrap();
    let (ctx, receiver) = test_context();
    (temp, server, ctx, receiver)
}

fn open(
    server: &mut RedscriptLanguageServer,
    ctx: &LspContext,
    path: &Path,
    text: &str,
    version: i32,
) -> crate::buffers::Buffers {
    let mut buffers = crate::buffers::Buffers::default();
    let uri = ctx.uri(path).unwrap();
    buffers.open(uri.clone(), text.into(), version);
    server
        .document_changed(path.to_owned(), buffers.get(&uri), ctx)
        .unwrap();
    buffers
}

/// Runs a save exactly as the protocol thread does: the server computes a
/// batch off the loop and the loop commits it, publishing the diff.
fn check_and_publish(server: &mut RedscriptLanguageServer, path: PathBuf, ctx: &LspContext) {
    if let Some(batch) = server.check(path, ctx).unwrap() {
        server.diagnostics.apply_and_flush(batch, ctx).unwrap();
    }
}

fn assert_native_loop_queries(text: &str, calls: &[&str]) {
    let (temp, mut server, ctx, _receiver) = fixture();
    let dependency = temp.path().join("dependency.reds");
    let declarations = "public func Init() -> Int32 { return 0; }\npublic func Condition() -> Bool { return false; }\npublic func Step() -> Int32 { return 1; }\npublic func Body() -> Int32 { return 2; }";
    let _dependency = open(&mut server, &ctx, &dependency, declarations, 1);
    let path = temp.path().join("loops.script");
    fs::write(&path, "function DiskOnly() {}").unwrap();
    server.files_changed(vec![path.clone()], &ctx).unwrap();
    let buffers = open(&mut server, &ctx, &path, text, 2);
    server
        .with_workspace_analysis(|unit, _, diagnostics, _| {
            assert!(diagnostics.is_empty(), "{diagnostics:?}");
            let id = server.workspace_snapshot.borrow_file_ids()[&dialect::identity(&path)];
            let function = unit
                .all_functions()
                .find(|function| function.span.file == id)
                .unwrap();
            // Each native loop needs its metadata-driven first-entry guard.
            assert_eq!(function.locals.len(), 1);
            assert!(function.locals[0].name.is_none());
            for name in calls {
                let pos = text.find(name).unwrap() as u32;
                assert!(
                    matches!(function.block.find_at(pos), Some(ir::Expr::Call { .. })),
                    "workspace lookup hid {name}"
                );
            }
            Ok(())
        })
        .unwrap();
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    for name in calls {
        let pos = text.find(name).unwrap() as u32 + 1;
        let loc = CodeLocation::new(Document::new(path.clone(), buffer), pos);
        let lsp::GotoDefinitionResponse::Array(locations) =
            server.definition_at(loc.clone(), &ctx).unwrap()
        else {
            panic!("expected definition locations for {name}");
        };
        assert_eq!(locations.len(), 1, "missing definition for {name}");
        assert_eq!(locations[0].uri, ctx.uri(&dependency).unwrap());
        assert_eq!(
            locations[0].range.start.line,
            declarations[..declarations.find(&format!("func {name}")).unwrap()]
                .bytes()
                .filter(|byte| *byte == b'\n')
                .count() as u32
        );
        let hover = server.hover_at(loc.clone(), &ctx).unwrap().unwrap();
        let lsp::HoverContents::Markup(contents) = hover.contents else {
            panic!("expected markup hover for {name}");
        };
        let typ = if *name == "Condition" {
            "Bool"
        } else {
            "Int32"
        };
        assert!(
            contents.value.contains(&format!("{name}() -> {typ}")),
            "unexpected hover for {name}: {}",
            contents.value
        );
        let start = text.find(name).unwrap();
        let line = text[..start].bytes().filter(|byte| *byte == b'\n').count() as u32;
        let column = (start - text[..start].rfind('\n').map_or(0, |index| index + 1)) as u32;
        assert_eq!(
            hover.range,
            Some(lsp::Range::new(
                lsp::Position::new(line, column),
                lsp::Position::new(line, column + name.len() as u32 + 2),
            ))
        );

        // Model completion's token erasure without publishing the broken buffer.
        let speculative = text.replace("Body()", "Body().unfinished");
        let mut query_buffers = crate::buffers::Buffers::default();
        let uri = ctx.uri(&path).unwrap();
        query_buffers.open(uri.clone(), speculative.clone(), 3);
        let start = speculative.find(".unfinished").unwrap();
        let query_loc = CodeLocation::new(
            Document::new(path.clone(), query_buffers.get(&uri).unwrap()),
            speculative.find(name).unwrap() as u32 + 1,
        );
        server
            .expr_at_with(
                query_loc,
                Some(start..start + ".unfinished".len()),
                None,
                |at| {
                    assert_eq!(at.func().unwrap().locals.len(), 1);
                    assert!(at.func().unwrap().locals[0].name.is_none());
                    assert!(
                        matches!(at.expr(), Some(ir::Expr::Call { .. })),
                        "speculative lookup hid {name}"
                    );
                    assert_eq!(at.expr_type().unwrap().to_string(), typ);
                    assert_eq!(
                        span_location(at.definition_span().unwrap(), at.sources(), &ctx).unwrap(),
                        locations[0]
                    );
                    assert!(
                        at.display()
                            .to_string()
                            .contains(&format!("{name}() -> {typ}"))
                    );
                    Ok(())
                },
                &ctx,
            )
            .unwrap();
    }
    server.workspace_snapshot.with_sources(|sources| {
        let id = server.workspace_snapshot.borrow_file_ids()[&dialect::identity(&path)];
        assert_eq!(sources.get(id).unwrap().source(), text);
    });
    assert_eq!(fs::read_to_string(path).unwrap(), "function DiskOnly() {}");
}

fn missing_external_root_diagnostics(initially_missing: bool) {
    let (temp, _server, ctx, receiver) = fixture();
    let external = tempdir();
    let root = external.path().join("nested/root");
    let removed = root.join("removed.script");
    let healthy = temp.path().join("healthy.script");
    let standalone_dir = tempdir();
    let standalone = standalone_dir.path().join("solo.script");
    fs::write(&healthy, "class {").unwrap();
    fs::write(&standalone, "class {").unwrap();
    if !initially_missing {
        fs::create_dir_all(&root).unwrap();
        fs::write(&removed, "class {").unwrap();
    }
    fs::write(
        temp.path().join(".redscript"),
        format!(
            "source_roots = [{:?}, {:?}]",
            temp.path().to_string_lossy().replace('\\', "/"),
            root.to_string_lossy().replace('\\', "/"),
        ),
    )
    .unwrap();
    // Exercise startup discovery too, before an LspContext is available.
    let mut server =
        RedscriptLanguageServer::new(&temp.path().join("cache.bin"), [temp.path()]).unwrap();
    assert_eq!(server.missing_roots.len(), usize::from(initially_missing));
    server.report_workspace_warnings(&ctx);
    let startup: Vec<_> = receiver.try_iter().collect();
    assert_eq!(
        startup.iter().any(|message| {
            let lsp_server::Message::Notification(notification) = message else {
                return false;
            };
            notification.method == "window/logMessage"
                && serde_json::from_value::<lsp::LogMessageParams>(notification.params.clone())
                    .is_ok_and(|params| params.typ == lsp::MessageType::WARNING)
        }),
        initially_missing
    );
    assert_eq!(
        startup.iter().any(|message| {
            let lsp_server::Message::Notification(notification) = message else {
                return false;
            };
            notification.method == "window/showMessage"
                && serde_json::from_value::<lsp::ShowMessageParams>(notification.params.clone())
                    .is_ok_and(|params| {
                        params.typ == lsp::MessageType::WARNING
                            && params.message.contains("Source root")
                    })
        }),
        initially_missing
    );
    check_and_publish(&mut server, standalone.clone(), &ctx);
    let initial = drain_diagnostics(&receiver);
    for path in [&healthy, &standalone] {
        assert!(
            initial.iter().any(
                |params| params.uri == ctx.uri(path).unwrap() && !params.diagnostics.is_empty()
            )
        );
    }
    if !initially_missing {
        assert!(initial.iter().any(
            |params| params.uri == ctx.uri(&removed).unwrap() && !params.diagnostics.is_empty()
        ));
        fs::remove_dir_all(&root).unwrap();
    }
    fs::write(&healthy, "class Healthy {}").unwrap();
    fs::write(&standalone, "class Solo {}").unwrap();
    server
        .files_changed(
            vec![root.clone(), healthy.clone(), standalone.clone()],
            &ctx,
        )
        .unwrap();
    let messages: Vec<_> = receiver.try_iter().collect();
    assert_eq!(
        messages.iter().any(|message| {
            let lsp_server::Message::Notification(notification) = message else {
                return false;
            };
            if notification.method != "window/logMessage" {
                return false;
            }
            let params: lsp::LogMessageParams =
                serde_json::from_value(notification.params.clone()).unwrap();
            params.typ == lsp::MessageType::WARNING
                && params
                    .message
                    .contains(&dialect::identity(&root).display().to_string())
                && params.message.contains("source_roots")
                && params.message.contains("Restore/create")
        }),
        !initially_missing,
    );
    assert!(!messages.iter().any(|message| {
        matches!(message, lsp_server::Message::Notification(notification)
                if notification.method == "textDocument/publishDiagnostics")
    }));
    check_and_publish(&mut server, healthy.clone(), &ctx);
    let publications = drain_diagnostics(&receiver);
    for path in [&healthy, &standalone]
        .into_iter()
        .chain((!initially_missing).then_some(&removed))
    {
        assert!(
                publications
                    .iter()
                    .any(|params| params.uri == ctx.uri(path).unwrap()
                        && params.diagnostics.is_empty()),
                "missing clear for {}",
                path.display()
            );
    }
    assert!(server.resolve_file(&removed).as_workspace().is_some());
    assert_eq!(server.workspace_snapshot.borrow_file_ids().len(), 1);
    assert_eq!(server.standalone_snapshots.len(), 1);
    // Missing roots must not block diagnostic updates on save either.
    for path in [&healthy, &standalone] {
        let _buffer = open(&mut server, &ctx, path, "class {", 7);
    }
    check_and_publish(&mut server, healthy.clone(), &ctx);
    let publications = drain_diagnostics(&receiver);
    for path in [&healthy, &standalone] {
        assert!(
            publications
                .iter()
                .any(|params| params.uri == ctx.uri(path).unwrap()
                    && params.version == Some(7)
                    && !params.diagnostics.is_empty())
        );
    }

    // Restoring and deleting the root again transitions warnings cleanly.
    receiver.try_iter().for_each(drop);
    fs::create_dir_all(&root).unwrap();
    server.files_changed(vec![root.clone()], &ctx).unwrap();
    let restored = drain_logs(&receiver);
    assert!(
        restored
            .iter()
            .all(|log| log.typ != lsp::MessageType::WARNING)
    );
    assert!(
        restored
            .iter()
            .any(|log| log.message.contains("is available again"))
    );

    fs::remove_dir_all(&root).unwrap();
    server.files_changed(vec![root.clone()], &ctx).unwrap();
    let re_deleted = drain_logs(&receiver);
    assert_eq!(
        re_deleted
            .iter()
            .filter(|log| log.typ == lsp::MessageType::WARNING)
            .count(),
        1
    );
}

fn dot_completions(
    server: &mut RedscriptLanguageServer,
    ctx: &LspContext,
    path: &Path,
    text: &str,
    version: i32,
) -> Arc<lsp::CompletionResponse> {
    let buffers = open(server, ctx, path, text, version);
    let buffer = buffers.get(&ctx.uri(path).unwrap()).unwrap();
    let pos = text.rfind('.').unwrap() as u32 + 1;
    server
        .completion_at(
            CodeLocation::new(Document::new(path.to_owned(), buffer), pos),
            ctx,
        )
        .unwrap()
}

fn server() -> RedscriptLanguageServer {
    RedscriptLanguageServer {
        workspace_folders: HashMap::new(),
        config_warnings: BTreeSet::new(),
        reported_config_warnings: BTreeSet::new(),
        io_warnings: BTreeSet::new(),
        reported_io_warnings: BTreeSet::new(),
        standalone_io_warnings: BTreeSet::new(),
        tracked_standalone_paths: HashSet::new(),
        workspace_snapshot: AnalysisSnapshot::default(),
        cached_fixes: HashMap::new(),
        overlays: HashMap::new(),
        standalone_snapshots: HashMap::new(),
        generation: 0,
        missing_roots: BTreeSet::new(),
        reported_missing_roots: BTreeSet::new(),
        warned_extensions: HashSet::new(),
        diagnostics: DiagnosticTracker::default(),
        completion_cache: Mutex::new(None),
        completion_generation: AtomicU64::new(1),
        workspace_rebuilds: 0,
    }
}

fn code_action_fixture() -> (RedscriptLanguageServer, LspContext, PathBuf) {
    let mut server = server();
    let (ctx, _) = test_context();
    let uri: lsp::Uri = "file:///C:/scripts/actions.reds".parse().unwrap();
    let path = dialect::identity(&crate::server::path_from_uri(&uri).unwrap());
    let text = "public class Test {}";
    server.overlays.insert(
        path.clone(),
        Overlay {
            text: text.into(),
            version: 1,
        },
    );
    let fixes = [(0, 10), (2, 4), (4, 6), (6, 6), (10, 12), (12, 14)]
        .into_iter()
        .map(|(start, end)| {
            (
                (start, end),
                vec![Fix {
                    kind: FixKind::MakeFieldPublic,
                    target_name: None,
                    diagnostic_range: None,
                    diagnostic_code: None,
                    uri: uri.clone(),
                    edit: lsp::TextEdit::new(lsp::Range::default(), format!("fix {start}")),
                    expected_source_hash: if start == 12 {
                        content_hash(b"stale")
                    } else {
                        content_hash(text.as_bytes())
                    },
                }],
            )
        })
        .collect();
    server.cached_fixes.insert(path.clone(), fixes);
    (server, ctx, path)
}

fn action_context(only: Option<Vec<lsp::CodeActionKind>>) -> lsp::CodeActionContext {
    lsp::CodeActionContext {
        diagnostics: vec![],
        only,
        trigger_kind: None,
    }
}

fn literal_actions(actions: lsp::CodeActionResponse) -> Vec<lsp::CodeAction> {
    actions
        .into_iter()
        .map(|action| {
            let lsp::CodeActionOrCommand::CodeAction(action) = action else {
                panic!("expected a code action");
            };
            action
        })
        .collect()
}

/// Round-trips every JSON number through `f64`, like a client that stores
/// parsed JSON in JavaScript numbers does.
fn round_trip_client_numbers(value: serde_json::Value) -> serde_json::Value {
    match value {
        serde_json::Value::Number(number) => {
            let float = number.as_f64().expect("finite JSON number");
            if float.fract() == 0.0 && float >= 0.0 {
                // JavaScript re-serializes integral doubles without a fraction.
                serde_json::Value::from(float as u64)
            } else {
                serde_json::json!(float)
            }
        }
        serde_json::Value::Array(items) => {
            items.into_iter().map(round_trip_client_numbers).collect()
        }
        serde_json::Value::Object(entries) => entries
            .into_iter()
            .map(|(key, value)| (key, round_trip_client_numbers(value)))
            .collect(),
        value => value,
    }
}

fn make_public_fix(uri: lsp::Uri, expected_source: &str) -> Fix {
    Fix {
        kind: FixKind::MakeFieldPublic,
        target_name: None,
        diagnostic_range: None,
        diagnostic_code: None,
        uri,
        edit: lsp::TextEdit::new(lsp::Range::default(), "public ".into()),
        expected_source_hash: content_hash(expected_source.as_bytes()),
    }
}

fn insert_cached_fix(
    server: &mut RedscriptLanguageServer,
    path: PathBuf,
    uri: lsp::Uri,
    text: &str,
) {
    server.overlays.insert(
        path.clone(),
        Overlay {
            text: text.into(),
            version: 1,
        },
    );
    server.cached_fixes.insert(
        path,
        BTreeMap::from([((0, 1), vec![make_public_fix(uri, text)])]),
    );
}

mod diagnostics;

mod completions;

mod code_actions;

mod workspace;

mod queries;
