use super::*;
use crate::test_support::{drain_diagnostics_for_uri, test_context};

#[test]
fn closing_standalone_file_drops_cached_fixes() {
    let (_temp, mut server, ctx, _receiver) = fixture();
    let external = tempdir();
    let path = dialect::identity(&external.path().join("solo.reds"));
    let text = "public class Test { let value: Int32; }";
    let uri = ctx.uri(&path).unwrap();
    insert_cached_fix(&mut server, path.clone(), uri, text);
    assert!(server.resolve_file(&path).as_workspace().is_none());
    assert!(server.cached_fixes.contains_key(&path));
    assert!(server.apply_document_overlay(&path, None, &ctx));
    assert!(!server.cached_fixes.contains_key(&path));
}

#[test]
fn rebuild_prunes_cached_fixes_for_removed_files() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let deleted = dialect::identity(&temp.path().join("deleted.reds"));
    fs::write(&deleted, "public class Deleted {}").unwrap();
    server.files_changed(vec![deleted.clone()], &ctx).unwrap();
    assert!(
        server
            .workspace_snapshot
            .borrow_file_ids()
            .contains_key(&deleted)
    );
    server.cached_fixes.insert(deleted.clone(), BTreeMap::new());

    fs::remove_file(&deleted).unwrap();
    server.files_changed(vec![deleted.clone()], &ctx).unwrap();
    server.collect_diagnostic_batch(&ctx, || false).unwrap();
    assert!(!server.cached_fixes.contains_key(&deleted));
}

#[test]
fn unchanged_formatting_and_fixes_reject_redmod_and_stale_targets() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("test.script");
    let buffers = open(&mut server, &ctx, &path, "class Native {}", 1);
    assert!(
        server
            .format_document(
                Document::new(path.clone(), buffers.get(&ctx.uri(&path).unwrap()).unwrap()),
                2,
                &ctx,
            )
            .unwrap()
            .is_empty()
    );
    let mut fix = Fix {
        kind: FixKind::MakeFieldPublic,
        target_name: None,
        diagnostic_range: None,
        diagnostic_code: None,
        uri: ctx.uri(&path).unwrap(),
        edit: lsp::TextEdit::new(lsp::Range::default(), "public ".into()),
        expected_source_hash: content_hash(b"class Native {}"),
    };
    assert!(!server.is_valid_fix(&fix));
    let community = temp.path().join("test.reds");
    let _buffers = open(
        &mut server,
        &ctx,
        &community,
        "public class Community {}",
        1,
    );
    fix.uri = ctx.uri(&community).unwrap();
    fix.expected_source_hash = content_hash(b"public class Community {}");
    assert!(server.is_valid_fix(&fix));
    fix.expected_source_hash = content_hash(b"");
    assert!(!server.is_valid_fix(&fix));
    let action = lsp::CodeAction {
        title: "stale".into(),
        data: Some(serde_json::to_value(FixRequest::FixOne(Box::new(fix))).unwrap()),
        ..Default::default()
    };
    assert!(
        server
            .code_action_resolve(action, &ctx)
            .unwrap()
            .edit
            .is_none()
    );
    // A community diagnostic can still propose an edit in another dialect.
    let redmod_fix = Fix {
        kind: FixKind::MakeFieldPublic,
        target_name: None,
        diagnostic_range: None,
        diagnostic_code: None,
        uri: ctx.uri(&path).unwrap(),
        edit: lsp::TextEdit::new(lsp::Range::default(), "public ".into()),
        expected_source_hash: content_hash(b"class Native {}"),
    };
    server
        .cached_fixes
        .entry(community)
        .or_default()
        .insert((0, 1), vec![redmod_fix]);
    let action = lsp::CodeAction {
        title: "fix all".into(),
        data: Some(
            serde_json::to_value(FixRequest::FixAll(
                FixKind::MakeFieldPublic,
                FixScope::Workspace(temp.path().to_path_buf()),
            ))
            .unwrap(),
        ),
        ..Default::default()
    };
    let resolved = server.code_action_resolve(action, &ctx).unwrap();
    // Every candidate fix is stale or from another dialect, so the fix-all
    // resolves to no edit rather than an empty workspace edit.
    assert!(resolved.edit.is_none());
}

#[test]
fn code_action_resolve_preserves_foreign_data_and_clears_own() {
    let (ctx, _receiver) = test_context();
    let server = server();
    let action = lsp::CodeAction {
        title: "Foreign".into(),
        data: Some(serde_json::json!({ "plugin": "other", "id": 7 })),
        ..Default::default()
    };
    let resolved = server.code_action_resolve(action.clone(), &ctx).unwrap();
    assert_eq!(resolved, action);
    assert!(resolved.edit.is_none());

    let own = lsp::CodeAction {
        title: "Fix all".into(),
        data: Some(
            serde_json::to_value(FixRequest::FixAll(
                FixKind::MakeFieldPublic,
                FixScope::Workspace(PathBuf::from("/workspace")),
            ))
            .unwrap(),
        ),
        ..Default::default()
    };
    let resolved = server.code_action_resolve(own, &ctx).unwrap();
    assert!(resolved.data.is_none());
}

#[test]
fn diagnostic_and_fix_ranges_use_utf16() {
    let sources = ast::SourceMap::new();
    let id = sources.push_back("test.reds", "let s = \"😀\"; error");
    let file = sources.get(id).unwrap();
    let start = file.source().find("error").unwrap() as u32;
    let range = span_range(Span::new(start, start + 5, id), file).unwrap();
    assert_eq!(range.start, lsp::Position::new(0, 14));
    assert_eq!(range.end, lsp::Position::new(0, 19));
}

#[test]
fn code_actions_select_all_overlapping_valid_fixes() {
    let (server, ctx, path) = code_action_fixture();
    for (span, expected) in [
        (0..10, 5), // Exact range, nested fixes and a zero-width diagnostic.
        (0..0, 2),  // Cursor at diagnostic start.
        (2..4, 3),  // Exact nested range, including its containing diagnostic.
        (3..5, 4),  // Partial overlap in both directions.
        (4..4, 3),  // Exclude the diagnostic ending here.
        (6..6, 3),  // Include a zero-width diagnostic at the cursor.
        (6..10, 3),
        (10..10, 2), // Exclude the diagnostic ending here.
        (12..14, 0), // Stale fixes are never offered.
    ] {
        let actions = literal_actions(
            server
                .code_action(path.clone(), span.clone(), action_context(None), &ctx)
                .unwrap(),
        );
        assert_eq!(actions.len(), expected, "selection {span:?}");
        assert!(
            actions
                .iter()
                .all(|action| action.kind == Some(lsp::CodeActionKind::QUICKFIX))
        );
        if !actions.is_empty() {
            assert_eq!(
                actions
                    .iter()
                    .filter(|action| action.title.contains("fix all"))
                    .count(),
                1
            );
        }
    }
    for only in [
        vec![],
        vec![lsp::CodeActionKind::REFACTOR],
        vec![lsp::CodeActionKind::new("quickfix.child")],
    ] {
        assert!(
            server
                .code_action(path.clone(), 0..10, action_context(Some(only)), &ctx)
                .unwrap()
                .is_empty()
        );
    }
    for only in [
        vec![lsp::CodeActionKind::QUICKFIX],
        vec![lsp::CodeActionKind::EMPTY],
        vec![lsp::CodeActionKind::REFACTOR, lsp::CodeActionKind::QUICKFIX],
    ] {
        assert!(
            !server
                .code_action(path.clone(), 0..10, action_context(Some(only)), &ctx)
                .unwrap()
                .is_empty()
        );
    }
    assert!(
        server
            .code_action(
                path.with_extension("script"),
                0..10,
                action_context(None),
                &ctx
            )
            .unwrap()
            .is_empty()
    );
}

#[test]
fn code_actions_negotiate_lazy_edits_and_preserve_properties_on_resolve() {
    let (mut server, mut ctx, path) = code_action_fixture();
    for support in [
        serde_json::json!({}),
        serde_json::json!({"dataSupport": true, "resolveSupport": {"properties": ["edit"]}}),
        serde_json::json!({"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}}, "resolveSupport": {"properties": ["edit"]}}),
        serde_json::json!({"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}}, "dataSupport": true, "resolveSupport": {"properties": ["command"]}}),
        serde_json::json!({"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}}, "dataSupport": true, "resolveSupport": {"properties": ["edit"]}}),
        serde_json::json!({"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}}, "dataSupport": true, "disabledSupport": true, "resolveSupport": {"properties": ["edit"]}}),
    ] {
        let lazy = support.get("codeActionLiteralSupport").is_some()
            && support.get("dataSupport") == Some(&serde_json::json!(true))
            && support.pointer("/resolveSupport/properties/0") == Some(&serde_json::json!("edit"));
        let disabled_supported = support.get("disabledSupport") == Some(&serde_json::json!(true));
        let capabilities =
            serde_json::from_value(serde_json::json!({"textDocument": {"codeAction": support}}))
                .unwrap();
        ctx.set_code_action_capabilities(&capabilities);
        let actions = literal_actions(
            server
                .code_action(path.clone(), 0..0, action_context(None), &ctx)
                .unwrap(),
        );
        assert_eq!(actions.len(), 2);
        for mut action in actions {
            assert_eq!(action.edit.is_none(), lazy);
            assert_eq!(action.data.is_some(), lazy);
            if !lazy {
                continue;
            }
            action.diagnostics = Some(vec![lsp::Diagnostic::new_simple(
                lsp::Range::default(),
                "diagnostic".into(),
            )]);
            action.command = Some(lsp::Command::new("command".into(), "test".into(), None));
            let is_fix_all = matches!(
                serde_json::from_value::<FixRequest>(action.data.clone().unwrap()),
                Ok(FixRequest::FixAll(..))
            );
            let mut resolved = server.code_action_resolve(action.clone(), &ctx).unwrap();
            assert!(resolved.edit.take().is_some());
            assert!(resolved.data.is_none());
            let mut expected = action.clone();
            expected.data = None;
            assert_eq!(resolved, expected);
            let mut foreign = action.clone();
            foreign.data = Some(serde_json::json!({"foreign": true}));
            assert_eq!(
                server.code_action_resolve(foreign.clone(), &ctx).unwrap(),
                foreign
            );
            if is_fix_all {
                continue;
            }

            // Simulate the target file changing so the cached fix is stale.
            server.overlays.get_mut(&path).unwrap().text = "changed".into();
            action.edit = Some(lsp::WorkspaceEdit::default());
            let mut stale = server.code_action_resolve(action.clone(), &ctx).unwrap();
            assert!(stale.edit.is_none());
            assert_eq!(stale.disabled.take().is_some(), disabled_supported);
            action.edit = None;
            action.data = None;
            assert_eq!(stale, action);
            server.overlays.get_mut(&path).unwrap().text = "public class Test {}".into();
        }
    }
}

/// LSP clients keep `CodeAction.data` as parsed JSON, where numbers are
/// IEEE 754 doubles and lose precision above `2^53`. Resolving a fix-one
/// action after such a round trip must still match the cached source hash.
#[test]
fn fix_one_survives_client_json_number_round_trip() {
    let (server, mut ctx, path) = code_action_fixture();
    ctx.set_code_action_capabilities(
        &serde_json::from_value(serde_json::json!({
            "textDocument": {"codeAction": {
                "codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}},
                "dataSupport": true,
                "resolveSupport": {"properties": ["edit"]},
            }},
        }))
        .unwrap(),
    );
    assert!(ctx.supports_code_action_resolve_edit());

    let actions = literal_actions(
        server
            .code_action(path, 0..0, action_context(None), &ctx)
            .unwrap(),
    );
    let mut action = actions
        .into_iter()
        .find(|action| action.title == "Make field public")
        .expect("fix one action");
    let payload = action.data.clone().unwrap();
    assert_eq!(
        payload["FixOne"]["expected_source_hash"]
            .as_str()
            .map(str::len),
        Some(16),
        "source hash must travel as text: {payload}"
    );

    action.data = Some(round_trip_client_numbers(payload));
    let resolved = server.code_action_resolve(action, &ctx).unwrap();
    assert!(resolved.disabled.is_none());
    assert!(resolved.edit.is_some());
}

#[test]
fn resolving_fix_all_preserves_cached_fixes() {
    let server = server();
    let (mut ctx, _receiver) = test_context();
    let uri: lsp::Uri = "file:///C:/scripts/test.reds".parse().unwrap();
    let mut server = server;
    server.overlays.insert(
        dialect::identity(&crate::server::path_from_uri(&uri).unwrap()),
        Overlay {
            text: Arc::from(""),
            version: 1,
        },
    );
    let kinds = [FixKind::MakeMethodPublic, FixKind::MakeFieldPublic];
    let fixes = kinds
        .into_iter()
        .enumerate()
        .map(|(i, kind)| {
            let start = i as u32;
            (
                (start, start + 1),
                vec![Fix {
                    kind,
                    target_name: None,
                    diagnostic_range: None,
                    diagnostic_code: None,
                    uri: uri.clone(),
                    expected_source_hash: content_hash(b""),
                    edit: lsp::TextEdit::new(
                        lsp::Range::new(
                            lsp::Position::new(0, start),
                            lsp::Position::new(0, start + 1),
                        ),
                        "public".into(),
                    ),
                }],
            )
        })
        .collect();
    server
        .cached_fixes
        .insert(PathBuf::from("test.reds"), fixes);
    let scope = FixScope::Standalone(PathBuf::from("test.reds"));

    for document_changes in [false, true] {
        ctx.set_code_action_capabilities(
            &serde_json::from_value(serde_json::json!({
                "workspace": { "workspaceEdit": { "documentChanges": document_changes } }
            }))
            .unwrap(),
        );
        for kind in [kinds[0], kinds[0], kinds[1]] {
            let action = lsp::CodeAction {
                data: Some(serde_json::to_value(FixRequest::FixAll(kind, scope.clone())).unwrap()),
                ..Default::default()
            };
            let resolved = server.code_action_resolve(action, &ctx).unwrap();
            let edit = resolved.edit.unwrap();
            if document_changes {
                let lsp::DocumentChanges::Edits(edits) = edit.document_changes.unwrap() else {
                    panic!("expected document edits");
                };
                assert_eq!(edits.len(), 1);
                assert_eq!(edits[0].text_document.uri, uri);
                assert_eq!(edits[0].text_document.version, Some(1));
                assert_eq!(edits[0].edits.len(), 1);
            } else {
                #[allow(clippy::mutable_key_type)]
                let changes = edit.changes.unwrap();
                assert_eq!(changes.len(), 1);
                assert_eq!(changes[&uri].len(), 1);
            }
            assert_eq!(
                server
                    .cached_fixes
                    .values()
                    .map(BTreeMap::len)
                    .sum::<usize>(),
                2
            );
        }
    }
}

#[test]
fn fix_all_standalone_scope_excludes_other_files() {
    let mut server = server();
    let (ctx, _receiver) = test_context();
    let text = "public class Test {}";
    let uri_a: lsp::Uri = "file:///C:/scripts/a.reds".parse().unwrap();
    let uri_b: lsp::Uri = "file:///C:/scripts/b.reds".parse().unwrap();
    let path_a = dialect::identity(&crate::server::path_from_uri(&uri_a).unwrap());
    let path_b = dialect::identity(&crate::server::path_from_uri(&uri_b).unwrap());
    insert_cached_fix(&mut server, path_a.clone(), uri_a.clone(), text);
    insert_cached_fix(&mut server, path_b, uri_b.clone(), text);

    let action = lsp::CodeAction {
        data: Some(
            serde_json::to_value(FixRequest::FixAll(
                FixKind::MakeFieldPublic,
                FixScope::Standalone(path_a),
            ))
            .unwrap(),
        ),
        ..Default::default()
    };
    let resolved = server.code_action_resolve(action, &ctx).unwrap();
    #[allow(clippy::mutable_key_type)]
    let changes = resolved.edit.unwrap().changes.unwrap();
    assert_eq!(changes.len(), 1);
    assert!(changes.contains_key(&uri_a));
    assert!(!changes.contains_key(&uri_b));
}

#[test]
fn fix_all_workspace_scope_excludes_other_workspaces() {
    let mut server = server();
    let (ctx, _receiver) = test_context();
    let root_a = tempdir();
    let root_b = tempdir();
    for root in [root_a.path(), root_b.path()] {
        server.workspace_folders.insert(
            root.to_path_buf(),
            WorkspaceConfig {
                roots: vec![root.to_path_buf()],
                format_settings: FormatSettings::default(),
                format_indent: None,
            },
        );
    }
    let text = "public class Test {}";
    let path_a = dialect::identity(&root_a.path().join("a.reds"));
    let path_b = dialect::identity(&root_b.path().join("b.reds"));
    let uri_a = ctx.uri(&path_a).unwrap();
    let uri_b = ctx.uri(&path_b).unwrap();
    insert_cached_fix(&mut server, path_a.clone(), uri_a.clone(), text);
    insert_cached_fix(&mut server, path_b.clone(), uri_b.clone(), text);
    assert_eq!(
        server.workspace_folder_for(&path_a),
        Some(root_a.path().to_path_buf())
    );
    assert_eq!(
        server.workspace_folder_for(&path_b),
        Some(root_b.path().to_path_buf())
    );

    let action = lsp::CodeAction {
        data: Some(
            serde_json::to_value(FixRequest::FixAll(
                FixKind::MakeFieldPublic,
                FixScope::Workspace(root_a.path().to_path_buf()),
            ))
            .unwrap(),
        ),
        ..Default::default()
    };
    let resolved = server.code_action_resolve(action, &ctx).unwrap();
    #[allow(clippy::mutable_key_type)]
    let changes = resolved.edit.unwrap().changes.unwrap();
    assert_eq!(changes.len(), 1);
    assert!(changes.contains_key(&uri_a));
    assert!(!changes.contains_key(&uri_b));
}

#[test]
fn unrelated_edits_preserve_valid_fixes() {
    let mut server = server();
    let (ctx, _receiver) = test_context();
    let text = "public class Test {}";
    let uri_a: lsp::Uri = "file:///C:/scripts/a.reds".parse().unwrap();
    let uri_b: lsp::Uri = "file:///C:/scripts/b.reds".parse().unwrap();
    let path_a = dialect::identity(&crate::server::path_from_uri(&uri_a).unwrap());
    let path_b = dialect::identity(&crate::server::path_from_uri(&uri_b).unwrap());
    insert_cached_fix(&mut server, path_a.clone(), uri_a.clone(), text);
    let fix = make_public_fix(uri_a, text);
    assert!(server.is_valid_fix(&fix));

    // Simulate editing another file and rebuilding; the cached fix for the
    // untouched file A must survive because validity is content-based.
    server.overlays.insert(
        path_b,
        Overlay {
            text: "public class Other {}".into(),
            version: 1,
        },
    );
    server.invalidate();

    assert!(server.is_valid_fix(&fix));
    assert!(server.cached_fixes.contains_key(&path_a));
    let action = lsp::CodeAction {
        data: Some(serde_json::to_value(FixRequest::FixOne(Box::new(fix))).unwrap()),
        ..Default::default()
    };
    assert!(
        server
            .code_action_resolve(action, &ctx)
            .unwrap()
            .edit
            .is_some()
    );
}

#[test]
fn workspace_edit_sorts_text_edits_per_file() {
    let server = server();
    let (ctx, _receiver) = test_context();
    let uri: lsp::Uri = "file:///C:/scripts/a.reds".parse().unwrap();
    let edit = |line: u32, text: &str| {
        lsp::TextEdit::new(
            lsp::Range::new(lsp::Position::new(line, 0), lsp::Position::new(line, 1)),
            text.to_owned(),
        )
    };
    let edits = vec![(uri.clone(), vec![edit(5, "e"), edit(1, "a"), edit(3, "c")])];
    #[allow(clippy::mutable_key_type)]
    let changes = server.workspace_edit(edits, &ctx).changes.unwrap();
    let lines: Vec<_> = changes
        .get(&uri)
        .unwrap()
        .iter()
        .map(|edit| edit.range.start.line)
        .collect();
    assert_eq!(lines, [1, 3, 5]);
}

#[test]
fn fix_all_disables_when_every_fix_is_stale() {
    let mut server = server();
    let (mut ctx, _receiver) = test_context();
    ctx.set_code_action_capabilities(
        &serde_json::from_value(serde_json::json!({
            "textDocument": {"codeAction": {"disabledSupport": true}}
        }))
        .unwrap(),
    );
    let uri: lsp::Uri = "file:///C:/scripts/a.reds".parse().unwrap();
    let path = dialect::identity(&crate::server::path_from_uri(&uri).unwrap());
    // The cached fix is stale: its expected source no longer matches the
    // current overlay text.
    insert_cached_fix(
        &mut server,
        path.clone(),
        uri.clone(),
        "public class Test {}",
    );
    server.overlays.insert(
        path.clone(),
        Overlay {
            text: "public class Other {}".into(),
            version: 1,
        },
    );

    let action = lsp::CodeAction {
        data: Some(
            serde_json::to_value(FixRequest::FixAll(
                FixKind::MakeFieldPublic,
                FixScope::Standalone(path),
            ))
            .unwrap(),
        ),
        ..Default::default()
    };
    let resolved = server.code_action_resolve(action, &ctx).unwrap();
    assert!(resolved.edit.is_none());
    assert!(resolved.disabled.is_some());
}

#[test]
fn quick_fixes_name_targets_link_diagnostics_and_keep_same_span_entries() {
    let (temp, mut server, ctx, receiver) = fixture();
    let owner = temp.path().join("owner.reds");
    let caller = temp.path().join("caller.reds");
    fs::write(
            &owner,
            "module Other\npublic class Vault { let first: Int32; let second: Int32; func Secret() {} }\npublic struct Record { public let x: Int32; }\n",
        )
        .unwrap();
    let caller_source = "import Other.*\nfunc Use(v: ref<Vault>) -> Int32 {\n  v.Secret();\n  let r = new Record(1);\n  v.first;\n  v.second;\n  return r.x;\n}\n";
    fs::write(&caller, caller_source).unwrap();
    check_and_publish(&mut server, caller.clone(), &ctx);

    let caller_uri = ctx.uri(&dialect::identity(&caller)).unwrap();
    let published = drain_diagnostics_for_uri(&receiver, &caller_uri)
        .into_iter()
        .next()
        .unwrap();
    assert_eq!(published.diagnostics.len(), 4, "{published:?}");

    let actions = literal_actions(
        server
            .code_action(
                caller.clone(),
                0..caller_source.len() as u32,
                lsp::CodeActionContext {
                    diagnostics: published.diagnostics.clone(),
                    only: None,
                    trigger_kind: None,
                },
                &ctx,
            )
            .unwrap(),
    );
    let titles: Vec<_> = actions.iter().map(|a| a.title.as_str()).collect();
    for expected in [
        "Make method `Secret` public",
        "Fix by using `Record` struct constructor",
        "Make field `first` public",
        "Make field `second` public",
        "Make field public - fix all in the workspace",
    ] {
        assert!(
            titles.contains(&expected),
            "missing {expected} in {titles:?}"
        );
    }
    let first_action = actions
        .iter()
        .find(|a| a.title == "Make field `first` public")
        .unwrap();
    assert_eq!(first_action.diagnostics.as_ref().map(Vec::len), Some(1));
    assert_eq!(
        first_action.diagnostics.as_ref().unwrap()[0].code,
        Some(lsp::NumberOrString::String("INACCESSIBLE_FIELD".into()))
    );

    // Two fixes stored at the exact same span are both returned.
    let caller_fixes = server
        .cached_fixes
        .get_mut(&dialect::identity(&caller))
        .unwrap();
    let sample = caller_fixes.values().next().unwrap()[0].clone();
    let mut second_same_span = sample.clone();
    second_same_span.target_name = Some("otherSameSpan".into());
    caller_fixes.insert((0, 1), vec![sample, second_same_span]);

    let same_span_actions = literal_actions(
        server
            .code_action(caller, 0..1, action_context(None), &ctx)
            .unwrap(),
    );
    assert!(
        same_span_actions
            .iter()
            .any(|a| a.title.contains("otherSameSpan"))
    );
}

#[test]
fn quick_fixes_cover_private_imports_deprecated_nameof_and_base_static_calls() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let owner = temp.path().join("owner.reds");
    let caller = temp.path().join("caller.reds");
    let owner_source = "module Other\nclass Hidden {}\npublic class Base { public static func Create() -> Int32 { return 1; } }\npublic class Child extends Base {}\n";
    let caller_source = "import Other.{Hidden, Base, Child}\nfunc Use() -> Int32 {\n  let _n = NameOf(Child);\n  return Child.Create();\n}\n";
    fs::write(&owner, owner_source).unwrap();
    fs::write(&caller, caller_source).unwrap();
    check_and_publish(&mut server, caller.clone(), &ctx);

    let actions = literal_actions(
        server
            .code_action(
                caller.clone(),
                0..caller_source.len() as u32,
                action_context(None),
                &ctx,
            )
            .unwrap(),
    );
    let titles: Vec<_> = actions.iter().map(|a| a.title.as_str()).collect();
    for expected in [
        "Make type `Hidden` public",
        "Replace with `NameOf<Child>()`",
        "Qualify static call as `Base.Create`",
    ] {
        assert!(
            titles.contains(&expected),
            "missing {expected} in {titles:?}"
        );
    }

    let owner_uri = ctx.uri(&dialect::identity(&owner)).unwrap();
    let caller_uri = ctx.uri(&dialect::identity(&caller)).unwrap();
    let mut owner_buf = crate::buffers::Buffer::new(owner_source.into());
    let mut caller_buf = crate::buffers::Buffer::new(caller_source.into());

    for title in [
        "Make type `Hidden` public",
        "Qualify static call as `Base.Create`",
        "Replace with `NameOf<Child>()`",
    ] {
        let action = actions.iter().find(|a| a.title == title).unwrap();
        #[allow(clippy::mutable_key_type)]
        let changes = action.edit.as_ref().unwrap().changes.as_ref().unwrap();
        if let Some(edits) = changes.get(&owner_uri) {
            for edit in edits {
                assert!(owner_buf.apply_edit(edit.range, edit.new_text.clone()));
            }
        }
        if let Some(edits) = changes.get(&caller_uri) {
            for edit in edits {
                assert!(caller_buf.apply_edit(edit.range, edit.new_text.clone()));
            }
        }
    }
    assert!(
        owner_buf
            .contents()
            .to_string()
            .contains("public class Hidden {}")
    );
    let fixed_caller = caller_buf.contents().to_string();
    assert!(fixed_caller.contains("NameOf<Child>()"), "{fixed_caller}");
    assert!(fixed_caller.contains("Base.Create()"), "{fixed_caller}");
}
