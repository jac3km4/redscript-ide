use super::*;
use crate::test_support::{drain_diagnostics, drain_logs};

#[test]
fn workspace_symbols_include_members_containers_and_type_kinds() {
    let (temp, _, ctx, _) = fixture();
    let community = temp.path().join("symbols.reds");
    fs::write(
        &community,
        "module Symbols\npublic class Base { public let inherited: Int32; }\n\
             public class Owner extends Base {\n\
               public let value: Int32;\n\
               public func Act() {}\n\
               public func Act(value: Int32) {}\n\
             }\npublic struct Record { public let count: Int32; }\n\
             public enum Choice { First = 0, Second = 1 }\n\
             public func Global() {}",
    )
    .unwrap();
    let native = temp.path().join("native.Script");
    fs::write(
        &native,
        "class NativeOwner { var nativeValue : Int32; function NativeAct() {} }\n\
             struct NativeRecord { var count : Int32; }\n\
             enum NativeChoice { First = 0, Second = 1 }",
    )
    .unwrap();
    let server =
        RedscriptLanguageServer::new(&temp.path().join("cache.bin"), [temp.path()]).unwrap();
    let lsp::WorkspaceSymbolResponse::Flat(symbols) = server.workspace_symbols("", &ctx).unwrap()
    else {
        panic!("expected flat workspace symbols");
    };
    for (name, kind, container, path) in [
        ("Symbols.Owner", lsp::SymbolKind::CLASS, None, &community),
        ("Symbols.Record", lsp::SymbolKind::STRUCT, None, &community),
        ("Symbols.Choice", lsp::SymbolKind::ENUM, None, &community),
        (
            "Symbols.Global",
            lsp::SymbolKind::FUNCTION,
            None,
            &community,
        ),
        (
            "value",
            lsp::SymbolKind::FIELD,
            Some("Symbols.Owner"),
            &community,
        ),
        (
            "Act",
            lsp::SymbolKind::METHOD,
            Some("Symbols.Owner"),
            &community,
        ),
        ("NativeRecord", lsp::SymbolKind::STRUCT, None, &native),
        ("NativeChoice", lsp::SymbolKind::ENUM, None, &native),
        (
            "nativeValue",
            lsp::SymbolKind::FIELD,
            Some("NativeOwner"),
            &native,
        ),
        (
            "NativeAct",
            lsp::SymbolKind::METHOD,
            Some("NativeOwner"),
            &native,
        ),
    ] {
        assert!(
            symbols.iter().any(|symbol| {
                symbol.name == name
                    && symbol.kind == kind
                    && symbol.container_name.as_deref() == container
                    && symbol.location.uri == ctx.uri(path).unwrap()
            }),
            "missing symbol {name}: {symbols:?}"
        );
    }
    assert_eq!(
        symbols.iter().filter(|symbol| symbol.name == "Act").count(),
        2
    );
    assert_eq!(
        symbols
            .iter()
            .filter(|symbol| symbol.name == "inherited")
            .count(),
        1
    );
    assert!(symbols.iter().all(|symbol| symbol.name != "Int32"));
    for (query, expected) in [
        (
            "",
            &[
                "Symbols.Owner",
                "Symbols.Record",
                "Symbols.Choice",
                "Symbols.Global",
                "NativeOwner",
                "NativeRecord",
                "NativeChoice",
            ][..],
        ),
        ("nativev", &["nativeValue"]),
        ("symbols.global", &["Symbols.Global"]),
        ("OWNER", &["Symbols.Owner", "NativeOwner"]),
        ("act", &["Act"]),
    ] {
        let lsp::WorkspaceSymbolResponse::Flat(filtered) =
            server.workspace_symbols(query, &ctx).unwrap()
        else {
            panic!("expected flat workspace symbols");
        };
        let names: Vec<_> = filtered.iter().map(|s| s.name.as_str()).collect();
        for expected in expected {
            assert!(
                names.contains(expected),
                "query {query:?} missed {expected}: {names:?}"
            );
        }
        if query == "nativev" {
            assert_eq!(filtered.len(), 1);
            assert_eq!(filtered[0].name, "nativeValue");
            assert_eq!(filtered[0].container_name.as_deref(), Some("NativeOwner"));
        }
        if query == "symbols.global" {
            assert!(names.contains(&"Symbols.Global"), "{names:?}");
        }
        if query == "act" {
            assert_eq!(filtered.iter().filter(|s| s.name == "Act").count(), 2);
        }
        if query == "OWNER" {
            assert_eq!(filtered.len(), 2);
        }
    }
}

#[test]
fn documents_changed_applies_a_batch_with_one_rebuild() {
    let (temp, mut server, ctx, receiver) = fixture();
    let a = temp.path().join("a.reds");
    let b = temp.path().join("b.reds");
    let mut buffers = crate::buffers::Buffers::default();
    let uri_a = ctx.uri(&a).unwrap();
    let uri_b = ctx.uri(&b).unwrap();
    buffers.open(uri_a.clone(), "public class A {}".into(), 1);
    buffers.open(uri_b.clone(), "public class B {}".into(), 1);
    server
        .documents_changed(
            &[
                (a.clone(), buffers.get(&uri_a)),
                (b.clone(), buffers.get(&uri_b)),
            ],
            &ctx,
        )
        .unwrap();
    let rebuilds = drain_logs(&receiver)
        .iter()
        .filter(|log| log.message.contains("Rebuild started"))
        .count();
    assert_eq!(rebuilds, 1);
    server
        .with_workspace_analysis(|_, symbols, _, _| {
            assert!(symbols.types().any(|(id, _)| id.as_str() == "A"));
            assert!(symbols.types().any(|(id, _)| id.as_str() == "B"));
            Ok(())
        })
        .unwrap();
}

#[test]
fn edits_use_cached_dependencies_until_filesystem_refresh() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let dependency = temp.path().join("dependency.reds");
    fs::write(&dependency, "public class Before {}").unwrap();
    server
        .files_changed(vec![dependency.clone()], &ctx)
        .unwrap();
    fs::write(&dependency, "public class After {}").unwrap();
    let path = temp.path().join("open.reds");
    let _buffers = open(&mut server, &ctx, &path, "public class Open {}", 1);
    server
        .with_workspace_analysis(|_, symbols, _, _| {
            assert!(symbols.types().any(|(id, _)| id.as_str() == "Before"));
            assert!(!symbols.types().any(|(id, _)| id.as_str() == "After"));
            assert!(symbols.types().any(|(id, _)| id.as_str() == "Open"));
            Ok(())
        })
        .unwrap();
    server.files_changed(vec![dependency], &ctx).unwrap();
    server
        .with_workspace_analysis(|_, symbols, _, _| {
            assert!(symbols.types().any(|(id, _)| id.as_str() == "After"));
            assert!(!symbols.types().any(|(id, _)| id.as_str() == "Before"));
            assert!(symbols.types().any(|(id, _)| id.as_str() == "Open"));
            Ok(())
        })
        .unwrap();
}

#[test]
fn mixed_live_snapshot_empty_replacement_and_standalone_safety() {
    let (temp, mut server, ctx, receiver) = fixture();
    let community = temp.path().join("a.reds");
    let redmod = temp.path().join("b.script");
    fs::write(&community, "public class Community {}").unwrap();
    fs::write(&redmod, "class Redmod { var value : Int32; }").unwrap();
    server
        .files_changed(vec![community.clone(), redmod.clone()], &ctx)
        .unwrap();
    assert_eq!(server.workspace_snapshot.borrow_file_ids().len(), 2);
    server
        .with_workspace_analysis(|_, symbols, diags, _| {
            assert!(diags.is_empty(), "{diags:?}");
            assert!(symbols.types().any(|(id, _)| id.as_str() == "Redmod"));
            Ok(())
        })
        .unwrap();
    let _buffers = open(&mut server, &ctx, &redmod, "", 5);
    server
        .with_workspace_analysis(|_, symbols, diags, _| {
            assert!(diags.is_empty(), "{diags:?}");
            assert!(!symbols.types().any(|(id, _)| id.as_str() == "Redmod"));
            Ok(())
        })
        .unwrap();
    server.workspace_snapshot.with(|cache| {
        let id = cache.file_ids[&dialect::identity(&redmod)];
        assert!(
            cache
                .analysis
                .parsed
                .modules
                .iter()
                .any(|(file, _)| *file == id)
        );
    });
    let external = tempdir();
    let standalone = external.path().join("solo.script");
    fs::write(&standalone, "class Standalone {}").unwrap();
    check_and_publish(&mut server, standalone.clone(), &ctx);
    assert_eq!(server.workspace_snapshot.borrow_file_ids().len(), 2);
    assert_eq!(
        server.standalone_snapshots[&dialect::identity(&standalone)]
            .borrow_file_ids()
            .len(),
        1
    );
    let _buffers = open(&mut server, &ctx, &redmod, "class {", 6);
    check_and_publish(&mut server, redmod.clone(), &ctx);
    let params = drain_diagnostics(&receiver);
    assert!(params.iter().any(|params| {
        params.version == Some(6)
            && params
                .diagnostics
                .iter()
                .any(|diag| diag.code == Some(lsp::NumberOrString::String("REDMOD_PARSE".into())))
    }));
}

#[test]
fn queries_use_all_overlays_without_mutating_active_sources() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let target = temp.path().join("target.script");
    let user = temp.path().join("user.script");
    let _target_buffers = open(
        &mut server,
        &ctx,
        &target,
        "class Target { public var value : Int32; }",
        1,
    );
    let text = "class User { function Test(obj : Target) : Int32 { return obj.value; } }";
    let buffers = open(&mut server, &ctx, &user, text, 1);
    let buffer = buffers.get(&ctx.uri(&user).unwrap()).unwrap();
    let loc = CodeLocation::new(
        Document::new(user.clone(), buffer),
        text.find("value").unwrap() as u32 + 1,
    );
    for _ in 0..3 {
        let definition = server.definition_at(loc.clone(), &ctx).unwrap();
        let lsp::GotoDefinitionResponse::Array(locations) = definition else {
            panic!("expected locations");
        };
        assert_eq!(locations.len(), 1);
        assert_eq!(
            dialect::identity(&crate::server::path_from_uri(&locations[0].uri).unwrap()),
            dialect::identity(&target)
        );
        server
            .patched_expr_at(loc.clone(), |_| Ok(()), &ctx)
            .unwrap();
    }
    assert_eq!(server.workspace_snapshot.borrow_file_ids().len(), 2);
    assert_eq!(
        server.workspace_snapshot.with_sources(ast::SourceMap::len),
        3
    );
    server
        .with_workspace_analysis(|_, _, diags, _| {
            assert!(diags.is_empty(), "{diags:?}");
            Ok(())
        })
        .unwrap();
    let zero = CodeLocation::new(Document::new(user, buffer), 0);
    assert!(
        matches!(&*server.completion_at(zero, &ctx).unwrap(), lsp::CompletionResponse::Array(items) if items.is_empty())
    );
}

#[test]
fn mixed_semantics_apply_to_workspace_and_query_snapshots() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let dependency = temp.path().join("dependency.reds");
    let _dependencies = open(
        &mut server,
        &ctx,
        &dependency,
        "public class Object {} public func Shared(flag: Bool) -> Int32 { if flag { let x: Int32 = 1; return x; } let x: Int32 = 2; return x; }",
        1,
    );
    let path = temp.path().join("arrays.script");
    let text = "function Test(obj: Object) -> Int32 { let values: array<Int32>; values.PushBack(Shared(true)); if (obj) { return values.Size(); } return 0; }";
    let buffers = open(&mut server, &ctx, &path, text, 2);
    server
        .with_workspace_analysis(|unit, _, diagnostics, _| {
            assert!(diagnostics.is_empty(), "{diagnostics:?}");
            assert!(unit.all_functions().any(|function| function.span.file
                == server.workspace_snapshot.borrow_file_ids()[&dialect::identity(&path)]));
            Ok(())
        })
        .unwrap();
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    let loc = CodeLocation::new(
        Document::new(path.clone(), buffer),
        text.find("Size").unwrap() as u32 + 2,
    );
    server
        .expr_at(
            loc,
            |at| {
                assert_eq!(
                    at.expr_type().map(|typ| typ.to_string()).as_deref(),
                    Some("Int32")
                );
                Ok(())
            },
            &ctx,
        )
        .unwrap();
    let _buffers = open(
        &mut server,
        &ctx,
        &path,
        "function Test(n: Int32) { if (n) {} }",
        3,
    );
    server
        .with_workspace_analysis(|_, _, diagnostics, _| {
            assert!(!diagnostics.is_empty());
            assert!(diagnostics.iter().any(|diag| diag.span().file
                == server.workspace_snapshot.borrow_file_ids()[&dialect::identity(&path)]));
            Ok(())
        })
        .unwrap();
}

#[test]
fn failed_redmod_inputs_do_not_block_valid_workspace_modules() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let good = temp.path().join("good.script");
    let _good = open(&mut server, &ctx, &good, "class Good {}", 1);
    let community = temp.path().join("community.reds");
    let _community = open(
        &mut server,
        &ctx,
        &community,
        "public class Community {}",
        1,
    );
    let bad = temp.path().join("bad.script");
    for text in ["class Generic<T> {}", "class {"] {
        let _bad = open(&mut server, &ctx, &bad, text, 2);
        server
            .with_workspace_analysis(|_, symbols, diagnostics, sources| {
                assert!(symbols.types().any(|(id, _)| id.as_str() == "Good"));
                assert!(symbols.types().any(|(id, _)| id.as_str() == "Community"));
                assert!(!symbols.types().any(|(id, _)| id.as_str() == "Generic"));
                let errors: Vec<_> = diagnostics
                    .iter()
                    .filter(|diag| {
                        sources.get(diag.span().file).unwrap().path() == dialect::identity(&bad)
                    })
                    .collect();
                assert!(!errors.is_empty());
                assert!(errors.iter().all(|diag| {
                    matches!(diag, Diagnostic::Custom(_, code, _, _) if code.starts_with("REDMOD_"))
                }));
                Ok(())
            })
            .unwrap();
    }
}

#[test]
fn ignored_overlay_is_excluded_from_workspace_compilation() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let text = "class Ignored { var value : Int32; }";
    let ignored = temp.path().join("ignored.script");
    fs::write(&ignored, text).unwrap();
    fs::write(temp.path().join(".ignore"), "ignored.script\n").unwrap();
    dialect::clear_path_caches();

    // The workspace walk skips the ignored file, and an open buffer for it
    // is treated as standalone instead of being injected into the workspace.
    let _buffers = open(&mut server, &ctx, &ignored, text, 1);
    assert!(server.resolve_file(&ignored).as_workspace().is_none());
    assert!(
        !server
            .workspace_snapshot
            .borrow_file_ids()
            .contains_key(&ignored)
    );
    assert!(server.standalone_snapshots.contains_key(&ignored));

    // Removing the ignore rule and refreshing restores workspace membership.
    fs::remove_file(temp.path().join(".ignore")).unwrap();
    server
        .files_changed(vec![temp.path().to_owned()], &ctx)
        .unwrap();
    assert!(server.resolve_file(&ignored).as_workspace().is_some());
    assert!(
        server
            .workspace_snapshot
            .borrow_file_ids()
            .contains_key(&ignored)
    );
}

#[test]
fn redmod_formatting_preserves_native_syntax_trivia_and_utf16_ranges() {
    let (temp, server, ctx, receiver) = fixture();
    let path = temp.path().join("format.script");
    let source = "class Test {\r\n// comment { 😀\r\noverride function Run() {\r\nvar text: String = \"first\n  second\"; // }\r\n/* block\n unmodified */\r\n}\r\n} // é😀";
    let expected = "class Test {\r\n    // comment { 😀\r\n    override function Run() {\r\n        var text: String = \"first\n  second\"; // }\r\n        /* block\n unmodified */\r\n    }\r\n} // é😀";
    let buffer = crate::buffers::Buffer::new(source.into());
    let edits = server
        .format_document(Document::new(path.clone(), &buffer), 2, &ctx)
        .unwrap();
    assert_eq!(edits.len(), 1);
    assert_eq!(edits[0].new_text, expected);
    assert_eq!(
        edits[0].range,
        lsp::Range::new(lsp::Position::new(0, 0), lsp::Position::new(8, 8))
    );
    let mut formatted = crate::buffers::Buffer::new(source.into());
    formatted.apply_edit(edits[0].range, edits[0].new_text.clone());
    assert_eq!(formatted.contents().to_string(), expected);
    assert!(
        server
            .format_document(Document::new(path.clone(), &formatted), 8, &ctx)
            .unwrap()
            .is_empty()
    );
    receiver.try_iter().for_each(drop);
    let invalid = crate::buffers::Buffer::new("function Broken( {".into());
    assert!(
        server
            .format_document(Document::new(path.clone(), &invalid), 4, &ctx)
            .unwrap()
            .is_empty()
    );
    assert!(
        drain_logs(&receiver)
            .iter()
            .any(|log| log.message.contains("Formatting skipped"))
    );
    assert!(
        server
            .format_document(
                Document::new(temp.path().join("unknown.txt"), &buffer),
                4,
                &ctx
            )
            .unwrap()
            .is_empty()
    );
    // No semantic validity is required for indentation-only formatting.
    assert!(ctx.uri(&path).is_ok());
}

#[test]
fn community_formatting_honors_client_tab_size() {
    let (temp, server, ctx, _receiver) = fixture();
    let path = temp.path().join("format.reds");
    let source = "public class Test {\npublic func Act() {\nreturn;\n}\n}\n";
    let buffer = crate::buffers::Buffer::new(source.into());
    let format = |tab: u16| {
        let edits = server
            .format_document(Document::new(path.clone(), &buffer), tab, &ctx)
            .unwrap();
        assert_eq!(edits.len(), 1, "expected one formatting edit");
        edits[0].new_text.clone()
    };
    assert!(format(2).contains("\n  public func Act"));
    assert!(format(4).contains("\n    public func Act"));
}

#[test]
fn standalone_edits_leave_the_workspace_snapshot_alone() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let workspace_path = temp.path().join("ws.reds");
    let _buffers = open(&mut server, &ctx, &workspace_path, "public class Ws {}", 1);
    let before = server.workspace_rebuilds;

    // A file outside every workspace root is analyzed standalone.
    let external = tempdir();
    let standalone_path = external.path().join("solo.reds");
    let _buffers = open(
        &mut server,
        &ctx,
        &standalone_path,
        "public class Solo {}",
        1,
    );
    assert!(
        server
            .standalone_snapshots
            .contains_key(&dialect::identity(&standalone_path))
    );
    assert_eq!(
        server.workspace_rebuilds, before,
        "a standalone edit must not rebuild the workspace snapshot"
    );

    // Editing the workspace file still rebuilds the workspace.
    let _buffers = open(&mut server, &ctx, &workspace_path, "public class Ws2 {}", 2);
    assert_eq!(server.workspace_rebuilds, before + 1);
}

#[test]
fn standalone_caches_are_reused_across_reloads_and_edits() {
    let (_temp, mut server, ctx, _receiver) = fixture();
    let external = tempdir();
    let first = external.path().join("first.reds");
    let second = external.path().join("second.reds");
    let _buffers = open(&mut server, &ctx, &first, "public class First {}", 1);
    let _buffers = open(&mut server, &ctx, &second, "public class Second {}", 1);
    // Force both snapshots so reuse can be observed without re-analysis.
    server.collect_diagnostic_batch(&ctx, || false).unwrap();

    let forced = |server: &RedscriptLanguageServer, path: &Path| {
        server
            .standalone_snapshots
            .get(&dialect::identity(path))
            .expect("standalone cache present")
            .analysis_is_forced()
    };
    assert!(forced(&server, &first));
    assert!(forced(&server, &second));

    // A reload, as every save triggers, must reuse untouched standalone
    // caches instead of re-interning the base-game symbols.
    server.rebuild_scoped(&ctx, true, true, true).unwrap();
    assert!(
        forced(&server, &first),
        "unchanged standalone cache was discarded on reload"
    );
    assert!(forced(&server, &second));

    // Editing one standalone file rebuilds only that file's cache.
    let _buffers = open(&mut server, &ctx, &first, "public class First2 {}", 2);
    assert!(
        !forced(&server, &first),
        "edited standalone cache must be rebuilt"
    );
    assert!(
        forced(&server, &second),
        "untouched standalone cache was discarded on edit"
    );
}
