use super::*;
use crate::test_support::{drain_diagnostics, drain_diagnostics_for_uri, drain_logs, test_context};

#[test]
fn document_symbols_use_unsaved_buffers_in_workspaces_and_standalone_files() {
    let (temp, mut server, ctx, _) = fixture();
    let external = tempdir();
    for root in [temp.path(), external.path()] {
        for (extension, saved, live, replacement) in [
            (
                "reds",
                "public class Saved {}",
                "public class Live { public let value: Int32; }",
                "public struct Changed {}",
            ),
            (
                "SCRIPT",
                "class Saved {}",
                "class Live { var value : Int32; }",
                "struct Changed {}",
            ),
        ] {
            let path = root.join(format!("outline.{extension}"));
            fs::write(&path, saved).unwrap();
            for (version, text, name) in
                [(1, live, "Live"), (2, replacement, "Changed"), (3, "", "")]
            {
                let buffers = open(&mut server, &ctx, &path, text, version);
                let uri = ctx.uri(&path).unwrap();
                let doc = Document::new(path.clone(), buffers.get(&uri).unwrap());
                let lsp::DocumentSymbolResponse::Nested(symbols) =
                    server.document_symbols(doc, &ctx).unwrap()
                else {
                    panic!("expected hierarchical document symbols");
                };
                if name.is_empty() {
                    assert!(symbols.is_empty());
                } else {
                    assert_eq!(symbols.len(), 1);
                    assert_eq!(symbols[0].name, name);
                    if version == 1 {
                        assert_eq!(symbols[0].children.as_ref().unwrap()[0].name, "value");
                    } else {
                        assert_eq!(symbols[0].kind, lsp::SymbolKind::STRUCT);
                    }
                }
                assert_eq!(fs::read_to_string(&path).unwrap(), saved);
            }
        }
    }
    let path = temp.path().join("new/nested/unsaved.script");
    let buffers = open(&mut server, &ctx, &path, "class NewFile {}", 1);
    let uri = ctx.uri(&path).unwrap();
    let lsp::DocumentSymbolResponse::Nested(symbols) = server
        .document_symbols(
            Document::new(path.clone(), buffers.get(&uri).unwrap()),
            &ctx,
        )
        .unwrap()
    else {
        panic!("expected hierarchical document symbols");
    };
    assert_eq!(symbols[0].name, "NewFile");
    assert!(!path.exists());
}

#[test]
fn startup_publishes_workspace_diagnostics() {
    let (temp, _server, ctx, receiver) = fixture();
    let path = temp.path().join("broken.reds");
    fs::write(&path, "public class {").unwrap();
    let mut server =
        RedscriptLanguageServer::new(&temp.path().join("cache.bin"), [temp.path()]).unwrap();
    server.report_workspace_warnings(&ctx);
    server.publish_all_diagnostics(&ctx).unwrap();
    let published = drain_diagnostics(&receiver);
    assert!(
        published.iter().any(|params| {
            params.uri == ctx.uri(&path).unwrap() && !params.diagnostics.is_empty()
        })
    );
}

#[test]
fn collect_diagnostic_batch_returns_a_batch_without_publishing() {
    let (temp, _server, ctx, receiver) = fixture();
    let path = temp.path().join("broken.reds");
    fs::write(&path, "public class {").unwrap();
    let mut server =
        RedscriptLanguageServer::new(&temp.path().join("cache.bin"), [temp.path()]).unwrap();
    server.report_workspace_warnings(&ctx);

    let batch = server
        .collect_diagnostic_batch(&ctx, || false)
        .unwrap()
        .unwrap();
    assert!(batch.compiler.contains_key(&dialect::identity(&path)));

    // Neither the produced batch nor an aborted collection may publish.
    let published = || drain_diagnostics(&receiver).len();
    assert_eq!(published(), 0);

    assert!(
        server
            .collect_diagnostic_batch(&ctx, || true)
            .unwrap()
            .is_none()
    );
    assert_eq!(published(), 0);
}

#[test]
fn diagnostics_are_only_published_on_save() {
    for standalone in [false, true] {
        let (temp, mut server, ctx, receiver) = fixture();
        let external = tempdir();
        let directory = if standalone {
            external.path()
        } else {
            temp.path()
        };
        let path = directory.join("test.script");
        fs::write(&path, "class {").unwrap();
        let publications = || drain_diagnostics(&receiver);

        server.files_changed(vec![path.clone()], &ctx).unwrap();
        let _buffers = open(&mut server, &ctx, &path, "class {", 1);
        assert!(publications().is_empty());

        check_and_publish(&mut server, path.clone(), &ctx);
        let saved = publications();
        assert_eq!(saved.len(), 1);
        assert_eq!(saved[0].uri, ctx.uri(&path).unwrap());
        assert_eq!(saved[0].version, Some(1));
        assert!(!saved[0].diagnostics.is_empty());

        let _buffers = open(&mut server, &ctx, &path, "class Fixed {}", 2);
        fs::write(&path, "class Fixed {}").unwrap();
        server.files_changed(vec![path.clone()], &ctx).unwrap();
        assert!(publications().is_empty());
        assert!(server.diagnostics.is_published(&dialect::identity(&path)));

        check_and_publish(&mut server, path.clone(), &ctx);
        let saved = publications();
        assert_eq!(saved.len(), 1);
        assert_eq!(saved[0].version, Some(2));
        assert!(saved[0].diagnostics.is_empty());

        let _buffers = open(&mut server, &ctx, &path, "class {", 3);
        check_and_publish(&mut server, path.clone(), &ctx);
        assert!(!publications()[0].diagnostics.is_empty());
        server.document_changed(path.clone(), None, &ctx).unwrap();
        server
            .change_workspace_folders(vec![], vec![], &ctx)
            .unwrap();
        assert!(publications().is_empty());
        check_and_publish(&mut server, path, &ctx);
        assert!(publications()[0].diagnostics.is_empty());
    }
}

#[test]
fn mixed_case_redmod_saved_and_live_snapshots() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let community = temp.path().join("community.reds");
    let mixed = temp.path().join("mixed.Script");
    let upper = temp.path().join("upper.SCRIPT");
    fs::write(&community, "public class Community {}").unwrap();
    fs::write(&mixed, "class MixedDisk {}").unwrap();
    fs::write(&upper, "class UpperDisk {}").unwrap();
    server
        .files_changed(vec![community, mixed.clone(), upper.clone()], &ctx)
        .unwrap();
    server
        .with_workspace_analysis(|_, symbols, diags, _| {
            assert!(diags.is_empty(), "{diags:?}");
            for name in ["Community", "MixedDisk", "UpperDisk"] {
                assert!(symbols.types().any(|(id, _)| id.as_str() == name));
            }
            Ok(())
        })
        .unwrap();
    let _mixed = open(&mut server, &ctx, &mixed, "class MixedLive {}", 1);
    let _upper = open(&mut server, &ctx, &upper, "class UpperLive {}", 1);
    let unsaved = temp.path().join("new.sCrIpT");
    let _unsaved = open(&mut server, &ctx, &unsaved, "class Unsaved {}", 1);
    assert_eq!(server.workspace_snapshot.borrow_file_ids().len(), 4);
    server
        .with_workspace_analysis(|_, symbols, diags, _| {
            assert!(diags.is_empty(), "{diags:?}");
            for name in ["Community", "MixedLive", "UpperLive", "Unsaved"] {
                assert!(symbols.types().any(|(id, _)| id.as_str() == name));
            }
            for name in ["MixedDisk", "UpperDisk"] {
                assert!(!symbols.types().any(|(id, _)| id.as_str() == name));
            }
            Ok(())
        })
        .unwrap();
}

#[test]
fn redmod_cast_type_navigation_and_unicode_syntax_diagnostics() {
    let (temp, mut server, ctx, receiver) = fixture();
    let target = temp.path().join("target.script");
    let _buffers = open(&mut server, &ctx, &target, "class Target {}", 1);
    let path = temp.path().join("cast.script");
    let text = "class User { function Test(obj : IScriptable) : Target { return (Target)obj; } }";
    let buffers = open(&mut server, &ctx, &path, text, 2);
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    let pos = text.find("(Target)").unwrap() as u32 + 3;
    let response = server
        .definition_at(
            CodeLocation::new(Document::new(path.clone(), buffer), pos),
            &ctx,
        )
        .unwrap();
    let lsp::GotoDefinitionResponse::Array(locations) = response else {
        panic!("expected definition locations");
    };
    assert_eq!(locations.len(), 1);
    assert_eq!(
        dialect::identity(&crate::server::path_from_uri(&locations[0].uri).unwrap()),
        dialect::identity(&target)
    );
    receiver.try_iter().for_each(drop);
    let text = "// é😀\r\nclass User { function Test() { var value : ; } }";
    let _buffers = open(&mut server, &ctx, &path, text, 3);
    check_and_publish(&mut server, path.clone(), &ctx);
    let params = drain_diagnostics(&receiver);
    let params = params
        .iter()
        .find(|params| params.version == Some(3))
        .unwrap();
    assert!(!params.diagnostics.is_empty());
    assert!(
        params
            .diagnostics
            .iter()
            .all(|diag| diag.range.start.line == 1)
    );
}

#[test]
fn nested_unsaved_overlay_survives_save_delete_and_close() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("nested/deeper/new.script");
    let identity = dialect::identity(&path);
    let _buffer = open(&mut server, &ctx, &path, "class Live {}", 1);
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(&path, "class Saved {}").unwrap();
    server.files_changed(vec![path.clone()], &ctx).unwrap();
    fs::remove_dir_all(temp.path().join("nested")).unwrap();
    server.files_changed(vec![path.clone()], &ctx).unwrap();
    assert_eq!(server.overlays.len(), 1);
    assert!(server.overlays.contains_key(&identity));
    assert_eq!(server.workspace_snapshot.borrow_file_ids().len(), 1);
    server
        .with_workspace_analysis(|_, symbols, diagnostics, _| {
            assert!(diagnostics.is_empty(), "{diagnostics:?}");
            assert!(symbols.types().any(|(id, _)| id.as_str() == "Live"));
            assert!(!symbols.types().any(|(id, _)| id.as_str() == "Saved"));
            Ok(())
        })
        .unwrap();
    server.document_changed(path, None, &ctx).unwrap();
    assert!(server.overlays.is_empty());
    assert!(server.workspace_snapshot.borrow_file_ids().is_empty());
}

#[test]
fn deleted_external_root_keeps_workspace_and_standalone_diagnostics_updating() {
    missing_external_root_diagnostics(false);
}

#[test]
fn initially_missing_root_keeps_workspace_and_standalone_diagnostics_updating() {
    missing_external_root_diagnostics(true);
}

#[test]
fn external_roots_watch_delete_and_configuration_reload() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let external = tempdir();
    let script = external.path().join("external.script");
    fs::write(&script, "class External {}").unwrap();
    fs::write(
        temp.path().join(".redscript"),
        format!(
            "source_roots = [ {:?} ]",
            external.path().to_string_lossy().replace('\\', "/")
        ),
    )
    .unwrap();
    server.files_changed(vec![], &ctx).unwrap();
    assert!(server.resolve_file(&script).as_workspace().is_some());
    assert_eq!(server.workspace_snapshot.borrow_file_ids().len(), 1);
    let _buffers = open(&mut server, &ctx, &script, "class Unsaved {}", 2);
    fs::remove_file(&script).unwrap();
    server.files_changed(vec![script.clone()], &ctx).unwrap();
    assert_eq!(server.workspace_snapshot.borrow_file_ids().len(), 1);
    server.document_changed(script, None, &ctx).unwrap();
    assert!(server.workspace_snapshot.borrow_file_ids().is_empty());
    server
        .change_workspace_folders(vec![], vec![temp.path().to_owned()], &ctx)
        .unwrap();
    assert!(server.workspace_folders.is_empty());
}

#[test]
fn added_workspace_folder_reports_configuration_errors() {
    let (_temp, mut server, ctx, receiver) = fixture();
    let added = tempdir();
    let dotfile = added.path().join(".redscript");
    fs::write(&dotfile, "source_roots = 123\n").unwrap();
    server
        .change_workspace_folders(vec![added.path().to_owned()], vec![], &ctx)
        .unwrap();
    server.publish_all_diagnostics(&ctx).unwrap();
    let dotfile_uri = ctx.uri(&dialect::identity(&dotfile)).unwrap();
    let messages: Vec<_> = receiver.try_iter().collect();
    assert!(messages.iter().any(|msg| {
        matches!(msg, lsp_server::Message::Notification(notif)
                if notif.method == "textDocument/publishDiagnostics"
                    && serde_json::from_value::<lsp::PublishDiagnosticsParams>(notif.params.clone())
                        .is_ok_and(|p| p.uri == dotfile_uri
                            && p.diagnostics.len() == 1
                            && p.diagnostics[0].code
                                == Some(lsp::NumberOrString::String("INVALID_CONFIG".into()))))
    }));
    assert!(messages.iter().any(|msg| {
        matches!(msg, lsp_server::Message::Notification(notif)
                if notif.method == "window/showMessage"
                    && serde_json::from_value::<lsp::ShowMessageParams>(notif.params.clone())
                        .is_ok_and(|p| p.typ == lsp::MessageType::WARNING
                            && p.message.contains("Invalid configuration")))
    }));
}

#[test]
fn dotfile_format_indent_overrides_client_tab_size() {
    let temp = tempdir();
    let cache = temp.path().join("cache.bin");
    fs::write(
        &cache,
        ScriptBundle::default().into_writeable().to_bytes().unwrap(),
    )
    .unwrap();
    fs::write(temp.path().join(".redscript"), "[format]\nindent = 3\n").unwrap();
    let server = RedscriptLanguageServer::new(&cache, [temp.path()]).unwrap();
    let (ctx, _) = test_context();
    let path = temp.path().join("format.reds");
    let buffer = crate::buffers::Buffer::new(
        "public class Test {\npublic func Act() {\nreturn;\n}\n}\n".into(),
    );
    let edits = server
        .format_document(Document::new(path, &buffer), 8, &ctx)
        .unwrap();
    assert_eq!(edits.len(), 1);
    assert!(edits[0].new_text.contains("\n   public func Act"));
}

#[test]
fn matching_diagnostics_require_identical_codes() {
    let fix = Fix {
        kind: FixKind::MakeFieldPublic,
        target_name: None,
        diagnostic_range: Some(lsp::Range::default()),
        diagnostic_code: Some("INACCESSIBLE_FIELD".into()),
        uri: "file:///C:/scripts/test.reds".parse().unwrap(),
        edit: lsp::TextEdit::new(lsp::Range::default(), String::new()),
        expected_source_hash: content_hash(b""),
    };
    let coded = |code: &str| lsp::Diagnostic {
        code: Some(lsp::NumberOrString::String(code.into())),
        ..Default::default()
    };
    assert_eq!(
        fix.matching_diagnostics(&[coded("INACCESSIBLE_FIELD")])
            .len(),
        1
    );
    assert!(fix.matching_diagnostics(&[coded("OTHER")]).is_empty());
    assert!(
        fix.matching_diagnostics(&[lsp::Diagnostic::default()])
            .is_empty()
    );
}

#[test]
fn diagnostics_include_codes_and_supported_tags() {
    let mut server = server();
    let root = PathBuf::from("C:/scripts");
    server.workspace_folders.insert(
        root.clone(),
        WorkspaceConfig {
            roots: vec![root.clone()],
            format_settings: FormatSettings::default(),
            format_indent: None,
        },
    );
    let sources = ast::SourceMap::new();
    let id = sources.push_back(root.join("test.reds"), "let unused = 1;\n");
    let diags = [
        Diagnostic::UnusedLocal(None, Span::new(4, 10, id)),
        Diagnostic::MissingFunctionBody(Span::new(0, 3, id)),
        Diagnostic::LoweringError(LowerError::DeprecatedNameOf(Span::new(11, 14, id))),
        Diagnostic::LoweringError(LowerError::RedundantDynCast(Span::new(14, 15, id))),
    ];
    let symbols = Symbols::with_default_types();
    let (mut ctx, receiver) = test_context();
    for supports_tags in [false, true] {
        if supports_tags {
            let capabilities = serde_json::from_value(serde_json::json!({
                "textDocument": { "publishDiagnostics": { "tagSupport": { "valueSet": [1, 2] } } }
            }))
            .unwrap();
            ctx.set_diagnostic_capabilities(&capabilities);
        }
        server
            .publish_diagnostics(&diags.iter().collect::<Vec<_>>(), &symbols, &sources, &ctx)
            .unwrap();
        let mut publications = drain_diagnostics(&receiver);
        assert_eq!(publications.len(), 1);
        let params = publications.remove(0);
        let unused = &params.diagnostics[1];
        assert_eq!(
            unused.code,
            Some(lsp::NumberOrString::String("UNUSED_LOCAL".into()))
        );
        assert_eq!(unused.source.as_deref(), Some("redscript"));
        assert_eq!(unused.severity, Some(lsp::DiagnosticSeverity::WARNING));
        assert_eq!(
            unused.tags,
            supports_tags.then(|| vec![lsp::DiagnosticTag::UNNECESSARY])
        );
        assert_eq!(
            params.diagnostics[0].severity,
            Some(lsp::DiagnosticSeverity::ERROR)
        );
        assert_eq!(params.diagnostics[0].tags, None);
        assert_eq!(
            params.diagnostics[2].tags,
            supports_tags.then(|| vec![lsp::DiagnosticTag::DEPRECATED])
        );
        assert_eq!(
            params.diagnostics[3].tags,
            supports_tags.then(|| vec![lsp::DiagnosticTag::UNNECESSARY])
        );
    }
}

#[test]
fn replacement_conflict_diagnostics_include_related_information() {
    let mut server = server();
    let root = PathBuf::from("C:/scripts");
    let previous_path = root.join("z-first.reds");
    let primary_path = root.join("a-second.reds");
    let sources = ast::SourceMap::new();
    use redscript_compiler_frontend::{Aggregate, FunctionType, Method, MethodFlags, TypeDef};

    let interner = TypeInterner::default();
    let mut reporter = DiagnosticReporter::default();
    let mut symbols = Symbols::with_default_types();
    let mut aggregate = Aggregate::default();
    aggregate.methods_mut().add(
        "Value",
        Method::new(MethodFlags::new(), FunctionType::default(), None, [], None),
    );
    symbols.add_type(
        interner.intern("Target"),
        TypeDef::new([], TypeSchema::Aggregate(aggregate.into()), []),
    );
    sources.push_back(&previous_path, "\n@replaceMethod(Target)\nfunc Value() {}");
    sources.push_back(&primary_path, "\n\n@replaceMethod(Target)\nfunc Value() {}");
    sources.populate_boot_lib();
    let (_, symbols) =
        redscript_compiler_api::infer_from_sources(&sources, symbols, &mut reporter, &interner);
    let diags = reporter.into_reported();
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert!(matches!(
        diags[0],
        Diagnostic::ReplaceMethodConflict(_, _, _, _)
    ));
    let (ctx, receiver) = test_context();
    server
        .publish_diagnostics(&diags.iter().collect::<Vec<_>>(), &symbols, &sources, &ctx)
        .unwrap();

    let mut publications = drain_diagnostics(&receiver);
    assert_eq!(publications.len(), 1);
    let params = publications.remove(0);
    assert_eq!(params.uri, ctx.uri(&primary_path).unwrap());
    assert_eq!(params.diagnostics.len(), 1);
    let diagnostic = &params.diagnostics[0];
    assert_eq!(
        diagnostic.code,
        Some(lsp::NumberOrString::String(
            "REPLACE_METHOD_CONFLICT".into()
        ))
    );
    assert_eq!(
        diagnostic.range,
        lsp::Range::new(lsp::Position::new(2, 0), lsp::Position::new(3, 15))
    );
    assert_eq!(
        diagnostic.related_information,
        Some(vec![lsp::DiagnosticRelatedInformation {
            location: lsp::Location {
                uri: ctx.uri(&previous_path).unwrap(),
                range: lsp::Range::new(lsp::Position::new(1, 0), lsp::Position::new(2, 15)),
            },
            message: "previous replacement is overridden here".into(),
        }])
    );
    assert!(receiver.try_recv().is_err());
}

#[test]
fn publishing_replaces_diagnostics_without_clearing_first() {
    let mut server = server();
    let root = PathBuf::from("C:/scripts");
    server.workspace_folders.insert(
        root.clone(),
        WorkspaceConfig {
            roots: vec![root.clone()],
            format_settings: FormatSettings::default(),
            format_indent: None,
        },
    );
    let sources = ast::SourceMap::new();
    let id = sources.push_back(root.join("test.reds"), "let unused = 1;\n");
    let diags = [Diagnostic::UnusedLocal(None, Span::new(4, 10, id))];
    let symbols = Symbols::with_default_types();
    let (ctx, receiver) = test_context();

    for _ in 0..2 {
        server
            .publish_diagnostics(&diags.iter().collect::<Vec<_>>(), &symbols, &sources, &ctx)
            .unwrap();
        let publications = drain_diagnostics(&receiver);
        assert_eq!(publications.len(), 1);
        assert_eq!(publications[0].diagnostics.len(), 1);
    }
    server
        .publish_diagnostics(&[], &symbols, &sources, &ctx)
        .unwrap();
    let publications = drain_diagnostics(&receiver);
    assert_eq!(publications.len(), 1);
    assert!(publications[0].diagnostics.is_empty());
    server
        .publish_diagnostics(&[], &symbols, &sources, &ctx)
        .unwrap();
    assert!(receiver.try_recv().is_err());
}

#[test]
fn publications_are_sorted_by_path_and_diagnostics_by_span_code_message() {
    let mut server = server();
    let root = PathBuf::from("C:/scripts");
    server.workspace_folders.insert(
        root.clone(),
        WorkspaceConfig {
            roots: vec![root.clone()],
            format_settings: FormatSettings::default(),
            format_indent: None,
        },
    );
    let sources = ast::SourceMap::new();
    let z = sources.push_back(root.join("z.reds"), "test");
    let a = sources.push_back(root.join("a.reds"), "test");
    let mut diags = [
        Diagnostic::UnusedLocal(None, Span::new(0, 1, z)),
        Diagnostic::UnusedLocal(None, Span::new(2, 3, a)),
        Diagnostic::UnknownIntrinsic("z", Span::new(0, 2, a)),
        Diagnostic::UnknownIntrinsic("a", Span::new(0, 2, a)),
        Diagnostic::MissingFunctionBody(Span::new(0, 2, a)),
        Diagnostic::UnusedLocal(None, Span::new(0, 1, a)),
    ];
    let expected = [5, 3, 2, 4, 1].map(|i| diags[i].to_string());
    let symbols = Symbols::with_default_types();
    let (ctx, receiver) = test_context();

    for _ in 0..2 {
        server
            .diagnostics
            .force_published([root.join("0.reds"), root.join("zz.reds")]);
        server
            .publish_diagnostics(&diags.iter().collect::<Vec<_>>(), &symbols, &sources, &ctx)
            .unwrap();
        let params = drain_diagnostics(&receiver);
        assert_eq!(
            params.iter().map(|p| p.uri.clone()).collect::<Vec<_>>(),
            ["0.reds", "a.reds", "z.reds", "zz.reds"]
                .map(|name| ctx.uri(&root.join(name)).unwrap())
        );
        assert!(params[0].diagnostics.is_empty());
        assert!(params[3].diagnostics.is_empty());
        assert_eq!(
            params[1]
                .diagnostics
                .iter()
                .map(|d| d.message.clone())
                .collect::<Vec<_>>(),
            expected
        );
        diags.reverse();
    }
    server
        .publish_diagnostics(&[], &symbols, &sources, &ctx)
        .unwrap();
    let cleared = drain_diagnostics(&receiver);
    assert_eq!(
        cleared.iter().map(|p| p.uri.clone()).collect::<Vec<_>>(),
        ["a.reds", "z.reds"].map(|name| ctx.uri(&root.join(name)).unwrap())
    );
    assert!(cleared.iter().all(|p| p.diagnostics.is_empty()));
}

#[test]
fn embedded_cache_loads_base_game_definitions() {
    let dir = tempdir();
    let file = dir.path().join("test.reds");
    fs::write(
        &file,
        "func Test(obj: ref<IScriptable>) -> Bool { return IsDefined(obj); }",
    )
    .unwrap();

    let server = RedscriptLanguageServer::embedded([dir.path()]).unwrap();
    server
        .with_workspace_analysis(|_, symbols, diagnostics, _| {
            assert!(
                diagnostics.is_empty(),
                "unexpected diagnostics: {diagnostics:?}"
            );
            assert!(
                symbols
                    .types()
                    .any(|(name, _)| name.as_str() == "IScriptable")
            );
            Ok(())
        })
        .unwrap();
}

#[test]
fn only_configured_caches_are_validated_eagerly() {
    let dir = tempdir();
    // Corrupt bytes are accepted without validation (analysis is deferred)
    // but rejected when eager validation is requested.
    let corrupt: CacheBytes = vec![0, 1, 2, 3].into();
    assert!(RedscriptLanguageServer::from_bytes(corrupt.clone(), [dir.path()], false).is_ok());
    assert!(RedscriptLanguageServer::from_bytes(corrupt, [dir.path()], true).is_err());
}

#[test]
fn unsupported_extensions_return_empty_queries_and_warn_once_for_uppercase_reds() {
    let (temp, mut server, ctx, receiver) = fixture();
    for name in ["notes.txt", "WrongCase.Reds", "UPPER.REDS"] {
        let path = temp.path().join(name);
        let text = "public class Test { public func Act() { this.Act(); } }";
        let buffers = open(&mut server, &ctx, &path, text, 1);
        let _buffers = open(&mut server, &ctx, &path, text, 2);
        let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
        let loc = CodeLocation::new(
            Document::new(path.clone(), buffer),
            text.find("Act();").unwrap() as u32,
        );
        assert!(server.hover_at(loc.clone(), &ctx).unwrap().is_none());
        assert!(matches!(
            &*server.completion_at(loc.clone(), &ctx).unwrap(),
            lsp::CompletionResponse::Array(items) if items.is_empty()
        ));
        assert!(matches!(
            server.definition_at(loc, &ctx).unwrap(),
            lsp::GotoDefinitionResponse::Array(locations) if locations.is_empty()
        ));
    }
    let mut warnings = Vec::new();
    let mut popups = Vec::new();
    for message in receiver.try_iter() {
        let lsp_server::Message::Notification(notification) = message else {
            continue;
        };
        match notification.method.as_str() {
            "window/logMessage" => {
                let params: lsp::LogMessageParams =
                    serde_json::from_value(notification.params).unwrap();
                if params.typ == lsp::MessageType::WARNING {
                    warnings.push(params.message);
                }
            }
            "window/showMessage" => {
                let params: lsp::ShowMessageParams =
                    serde_json::from_value(notification.params).unwrap();
                if params.typ == lsp::MessageType::WARNING {
                    popups.push(params.message);
                }
            }
            _ => {}
        }
    }
    for messages in [&warnings, &popups] {
        assert_eq!(messages.len(), 2, "{messages:?}");
        assert!(messages.iter().any(|msg| msg.contains("WrongCase.Reds")));
        assert!(messages.iter().any(|msg| msg.contains("UPPER.REDS")));
        assert!(messages.iter().all(|msg| msg.contains("lowercase '.reds'")));
    }
}

#[test]
fn invalid_dotfile_publishes_config_diagnostic_and_preserves_workspace_analysis() {
    let (temp, _server, ctx, receiver) = fixture();
    let external = tempdir();
    let external_file = external.path().join("ext.reds");
    fs::write(&external_file, "public class ExternalType {}").unwrap();
    let local_file = temp.path().join("local.reds");
    fs::write(&local_file, "public class LocalType {}").unwrap();
    let dotfile = temp.path().join(".redscript");
    fs::write(&dotfile, "unknown_key = true\n").unwrap();

    // Startup with broken .redscript still succeeds using default roots.
    let mut server =
        RedscriptLanguageServer::new(&temp.path().join("cache.bin"), [temp.path()]).unwrap();
    server.report_workspace_warnings(&ctx);
    server.publish_all_diagnostics(&ctx).unwrap();
    server
        .with_workspace_analysis(|_, symbols, _, _| {
            assert!(symbols.types().any(|(id, _)| id.as_str() == "LocalType"));
            Ok(())
        })
        .unwrap();
    let dotfile_uri = ctx.uri(&dialect::identity(&dotfile)).unwrap();
    let startup_messages: Vec<_> = receiver.try_iter().collect();
    assert!(startup_messages.iter().any(|msg| {
            matches!(msg, lsp_server::Message::Notification(notif)
                if notif.method == "textDocument/publishDiagnostics"
                    && serde_json::from_value::<lsp::PublishDiagnosticsParams>(notif.params.clone())
                        .is_ok_and(|p| p.uri == dotfile_uri
                            && p.diagnostics.len() == 1
                            && p.diagnostics[0].code == Some(lsp::NumberOrString::String("INVALID_CONFIG".into()))
                            && p.diagnostics[0].range.end.character > 0))
        }));

    // Fixing .redscript clears INVALID_CONFIG and activates external roots + template warnings.
    fs::write(
        &dotfile,
        format!(
            "source_roots = [{:?}, \"{{REDSCRIPT_IDE_UNSET_TEST_VAR}}/missing\"]\n",
            external.path().to_string_lossy().replace('\\', "/"),
        ),
    )
    .unwrap();
    check_and_publish(&mut server, dotfile.clone(), &ctx);
    let fixed_messages: Vec<_> = receiver.try_iter().collect();
    assert!(fixed_messages.iter().any(|msg| {
        matches!(msg, lsp_server::Message::Notification(notif)
                if notif.method == "textDocument/publishDiagnostics"
                    && serde_json::from_value::<lsp::PublishDiagnosticsParams>(notif.params.clone())
                        .is_ok_and(|p| p.uri == dotfile_uri && p.diagnostics.is_empty()))
    }));
    assert!(fixed_messages.iter().any(|msg| {
        matches!(msg, lsp_server::Message::Notification(notif)
                if notif.method == "window/logMessage"
                    && serde_json::from_value::<lsp::LogMessageParams>(notif.params.clone())
                        .is_ok_and(|p| p.typ == lsp::MessageType::WARNING
                            && p.message.contains("REDSCRIPT_IDE_UNSET_TEST_VAR")))
    }));
    assert!(fixed_messages.iter().any(|msg| {
        matches!(msg, lsp_server::Message::Notification(notif)
                if notif.method == "window/showMessage"
                    && serde_json::from_value::<lsp::ShowMessageParams>(notif.params.clone())
                        .is_ok_and(|p| p.typ == lsp::MessageType::WARNING
                            && p.message.contains("REDSCRIPT_IDE_UNSET_TEST_VAR")))
    }));
    server
        .with_workspace_analysis(|_, symbols, _, _| {
            assert!(symbols.types().any(|(id, _)| id.as_str() == "ExternalType"));
            Ok(())
        })
        .unwrap();

    // Breaking .redscript mid-session preserves the previous valid roots while reporting the error.
    fs::write(&dotfile, "source_roots = 123\n").unwrap();
    check_and_publish(&mut server, dotfile, &ctx);
    server
        .with_workspace_analysis(|_, symbols, _, _| {
            assert!(symbols.types().any(|(id, _)| id.as_str() == "ExternalType"));
            Ok(())
        })
        .unwrap();
    let broken_again: Vec<_> = receiver.try_iter().collect();
    assert!(broken_again.iter().any(|msg| {
        matches!(msg, lsp_server::Message::Notification(notif)
                if notif.method == "textDocument/publishDiagnostics"
                    && serde_json::from_value::<lsp::PublishDiagnosticsParams>(notif.params.clone())
                        .is_ok_and(|p| p.uri == dotfile_uri && !p.diagnostics.is_empty()))
    }));
}

#[test]
fn standalone_read_warning_can_repeat_after_recovery() {
    let (_temp, mut server, ctx, receiver) = fixture();
    let external = tempdir();
    let bad = dialect::identity(&external.path().join("bad.reds"));
    server.tracked_standalone_paths.insert(bad.clone());
    let warnings = || -> Vec<String> {
        drain_logs(&receiver)
            .into_iter()
            .filter(|params| params.typ == lsp::MessageType::WARNING)
            .map(|params| params.message)
            .collect()
    };
    let is_encoding_warning =
        |warning: &String| warning.contains("bad.reds") && warning.contains("not valid UTF-8");

    fs::write(&bad, b"public class Bad { \xff }").unwrap();
    server.rebuild_scoped(&ctx, false, false, true).unwrap();
    let logs = warnings();
    assert!(logs.iter().any(is_encoding_warning), "{logs:?}");
    assert!(server.io_warnings.iter().any(is_encoding_warning));

    fs::write(&bad, "public class Good {}").unwrap();
    server.rebuild_scoped(&ctx, false, false, true).unwrap();
    assert!(!server.io_warnings.iter().any(is_encoding_warning));
    assert!(!server.reported_io_warnings.iter().any(is_encoding_warning));

    fs::write(&bad, b"public class Bad { \xff }").unwrap();
    server.rebuild_scoped(&ctx, false, false, true).unwrap();
    let logs = warnings();
    assert!(logs.iter().any(is_encoding_warning), "{logs:?}");
}

#[test]
fn non_utf8_files_and_invalid_roots_are_isolated_with_diagnostics() {
    let (temp, _server, ctx, receiver) = fixture();
    let healthy = temp.path().join("healthy.reds");
    fs::write(&healthy, "public class Healthy {}").unwrap();
    let bad_utf8 = temp.path().join("bad_encoding.reds");
    fs::write(&bad_utf8, b"public class Bad { // \xff\xfe }\n").unwrap();
    fs::write(
        temp.path().join(".redscript"),
        format!(
            "source_roots = [\".\", {:?}]\n",
            healthy
                .join("not-a-dir")
                .to_string_lossy()
                .replace('\\', "/"),
        ),
    )
    .unwrap();

    let mut server =
        RedscriptLanguageServer::new(&temp.path().join("cache.bin"), [temp.path()]).unwrap();
    server.report_workspace_warnings(&ctx);
    server.publish_all_diagnostics(&ctx).unwrap();
    server
        .with_workspace_analysis(|_, symbols, _, _| {
            assert!(symbols.types().any(|(id, _)| id.as_str() == "Healthy"));
            Ok(())
        })
        .unwrap();

    let bad_uri = ctx.uri(&dialect::identity(&bad_utf8)).unwrap();
    let initial: Vec<_> = receiver.try_iter().collect();
    assert!(initial.iter().any(|msg| {
            matches!(msg, lsp_server::Message::Notification(notif)
                if notif.method == "textDocument/publishDiagnostics"
                    && serde_json::from_value::<lsp::PublishDiagnosticsParams>(notif.params.clone())
                        .is_ok_and(|p| p.uri == bad_uri
                            && p.diagnostics.len() == 1
                            && p.diagnostics[0].code == Some(lsp::NumberOrString::String("INVALID_UTF8".into()))))
        }));
    assert!(initial.iter().any(|msg| {
        matches!(msg, lsp_server::Message::Notification(notif)
                if notif.method == "window/logMessage"
                    && serde_json::from_value::<lsp::LogMessageParams>(notif.params.clone())
                        .is_ok_and(|p| p.typ == lsp::MessageType::WARNING
                            && p.message.contains("Skipping invalid source root")))
    }));
    assert!(initial.iter().any(|msg| {
        matches!(msg, lsp_server::Message::Notification(notif)
                if notif.method == "window/showMessage"
                    && serde_json::from_value::<lsp::ShowMessageParams>(notif.params.clone())
                        .is_ok_and(|p| p.typ == lsp::MessageType::WARNING
                            && p.message.contains("Skipping invalid source root")))
    }));

    // Re-saving as valid UTF-8 with a syntax error replaces INVALID_UTF8 with SYNTAX_ERR cleanly.
    fs::write(&bad_utf8, "public class {").unwrap();
    check_and_publish(&mut server, bad_utf8.clone(), &ctx);
    let bad_pubs = drain_diagnostics_for_uri(&receiver, &bad_uri);
    assert_eq!(bad_pubs.len(), 1, "{bad_pubs:?}");
    assert_eq!(
        bad_pubs[0].diagnostics[0].code,
        Some(lsp::NumberOrString::String("SYNTAX_ERR".into()))
    );

    // Fixing the file clears diagnostics and exposes its symbols.
    fs::write(&bad_utf8, "public class Recovered {}").unwrap();
    check_and_publish(&mut server, bad_utf8, &ctx);
    let cleared = drain_diagnostics_for_uri(&receiver, &bad_uri);
    assert_eq!(cleared.len(), 1);
    assert!(cleared[0].diagnostics.is_empty());
    server
        .with_workspace_analysis(|_, symbols, _, _| {
            assert!(symbols.types().any(|(id, _)| id.as_str() == "Recovered"));
            Ok(())
        })
        .unwrap();
}

#[test]
fn redmod_capability_diagnostics_explain_analyzer_scope_and_link_docs() {
    let (temp, mut server, ctx, receiver) = fixture();
    let path = temp.path().join("capability.script");
    let _buffers = open(
        &mut server,
        &ctx,
        &path,
        "class Example { var first, second: Int32 = 1; }",
        1,
    );
    check_and_publish(&mut server, path.clone(), &ctx);
    let uri = ctx.uri(&dialect::identity(&path)).unwrap();
    let published = drain_diagnostics_for_uri(&receiver, &uri);
    assert_eq!(published.len(), 1);
    let diag = &published[0].diagnostics[0];
    assert_eq!(diag.severity, Some(lsp::DiagnosticSeverity::ERROR));
    assert_eq!(diag.source.as_deref(), Some("redscript"));
    assert_eq!(
        diag.code,
        Some(lsp::NumberOrString::String("REDMOD_CAPABILITY".into()))
    );
    assert!(
        diag.message
            .starts_with("unsupported by IDE REDmod analyzer:"),
        "{}",
        diag.message
    );
    assert_eq!(
        diag.code_description
            .as_ref()
            .map(|desc| desc.href.as_str()),
        Some(REDMOD_SUBSET_DOCS_URL)
    );
}
