use super::*;
use crate::test_support::{drain_logs, test_context};

#[test]
fn member_results_are_reused_only_for_prefix_changes() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("completion.reds");
    let dependency = temp.path().join("dependency.reds");
    let mut previous = None;
    for (version, prefix) in [(1, ""), (2, "V"), (3, "Val")] {
        let text = format!(
            "public class Host {{ public func Value() -> Int32 {{ return 1; }} }} \
                 public func Test(host: ref<Host>) {{ host.{prefix}; }}"
        );
        let buffers = open(&mut server, &ctx, &path, &text, version);
        let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
        let loc = CodeLocation::new(
            Document::new(path.clone(), buffer),
            text.rfind("; }").unwrap() as u32,
        );
        let response = server.completion_at(loc, &ctx).unwrap();
        let lsp::CompletionResponse::Array(items) = &*response else {
            panic!("expected completion items");
        };
        assert!(items.iter().any(|item| item.label.starts_with("Value")));
        if let Some(previous) = previous {
            assert!(Arc::ptr_eq(&previous, &response));
        }
        previous = Some(response);
    }
    let _buffers = open(&mut server, &ctx, &dependency, "public class Other {}", 1);
    let text = "public class Host { public func Value() -> Int32 { return 1; } } \
                    public func Test(host: ref<Host>) { host.Val; }";
    let buffers = open(&mut server, &ctx, &path, text, 4);
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    let loc = CodeLocation::new(
        Document::new(path.clone(), buffer),
        text.rfind("; }").unwrap() as u32,
    );
    let changed = server.completion_at(loc.clone(), &ctx).unwrap();
    assert!(!Arc::ptr_eq(&previous.unwrap(), &changed));
    server.files_changed(vec![dependency], &ctx).unwrap();
    let refreshed = server.completion_at(loc, &ctx).unwrap();
    assert!(!Arc::ptr_eq(&changed, &refreshed));
}

#[test]
fn adapted_completions_are_reused_across_prefix_edits() {
    let (temp, mut server, mut ctx, _receiver) = fixture();
    ctx.set_presentation_capabilities(
        &serde_json::from_value(serde_json::json!({
            "textDocument": {"completion": {"completionItem": {
                "snippetSupport": true,
                "labelDetailsSupport": true,
                "documentationFormat": ["markdown"],
            }}},
        }))
        .unwrap(),
    );
    let path = temp.path().join("completion.reds");
    let text = |prefix: &str| {
        format!(
            "public class Host {{ public func Value() -> Int32 {{ return 1; }} }} \
                 public func Test(host: ref<Host>) {{ host.{prefix}; }}"
        )
    };
    let mut previous = None;
    for (version, prefix) in [(1, ""), (2, "V"), (3, "Val")] {
        let text = text(prefix);
        let buffers = open(&mut server, &ctx, &path, &text, version);
        let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
        let loc = CodeLocation::new(
            Document::new(path.clone(), buffer),
            text.rfind("; }").unwrap() as u32,
        );
        let response = server.completion_for_client(loc, &ctx).unwrap();
        let lsp::CompletionResponse::Array(items) = &*response else {
            panic!("expected completion items");
        };
        let value = items.iter().find(|item| item.label == "Value").unwrap();
        assert!(value.label_details.is_some());
        assert_eq!(
            value.insert_text_format,
            Some(lsp::InsertTextFormat::SNIPPET)
        );
        if let Some(previous) = &previous {
            assert!(Arc::ptr_eq(previous, &response));
        }
        previous = Some(response);
    }

    // A different presentation must adapt the cached raw response afresh
    // rather than reuse the one adapted for the negotiated capabilities.
    let adapted = previous.unwrap();
    ctx.set_presentation_capabilities(&lsp::ClientCapabilities::default());
    let text = text("Val");
    let buffers = open(&mut server, &ctx, &path, &text, 4);
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    let loc = CodeLocation::new(
        Document::new(path.clone(), buffer),
        text.rfind("; }").unwrap() as u32,
    );
    let plain = server.completion_for_client(loc, &ctx).unwrap();
    assert!(!Arc::ptr_eq(&adapted, &plain));
    let lsp::CompletionResponse::Array(items) = &*plain else {
        panic!("expected completion items");
    };
    let value = items.iter().find(|item| item.label == "Value").unwrap();
    assert!(value.label_details.is_none());
    assert_eq!(
        value.insert_text_format,
        Some(lsp::InsertTextFormat::PLAIN_TEXT)
    );
}

#[test]
fn query_logging_explains_missing_hover_and_non_member_completion() {
    let (temp, mut server, ctx, receiver) = fixture();
    let path = temp.path().join("empty.script");
    let buffers = open(&mut server, &ctx, &path, "", 7);
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    let loc = CodeLocation::new(Document::new(path, buffer), 0);
    assert!(server.hover_at(loc.clone(), &ctx).unwrap().is_none());
    server.completion_at(loc, &ctx).unwrap();
    let logs = drain_logs(&receiver);
    assert!(
        logs.iter()
            .any(|log| log.message.contains("Rebuild started"))
    );
    assert!(logs.iter().any(|log| {
        log.message.contains("Rebuild finished generation=") && log.message.contains("elapsed_ms=")
    }));
    assert!(logs.iter().any(|log| {
        log.message.contains("Query path=")
            && log.message.contains("version=Some(7)")
            && log.message.contains("workspace=true")
    }));
    assert!(logs.iter().any(|log| {
        log.message.contains("Query result")
            && log.message.contains("ast_match=false")
            && log.message.contains("expression=false")
    }));
    assert!(logs.iter().any(|log| {
        log.message.contains("Hover payload content_bytes=0")
            && log.message.contains("range=None")
            && log.message.contains("contains_requested_byte=None")
    }));
    assert!(logs.iter().any(|log| {
        log.message.contains("Completion empty")
            && log.message.contains("only member completion is supported")
    }));
}

#[test]
fn member_completion_ranges_preserve_utf8_boundaries() {
    for (source, cursor, expected) in [
        ("values.", 7, Some(6..7)),
        ("values.Size", 8, Some(6..11)),
        ("values.é", 9, Some(6..9)),
        ("values.é", 8, None),
        ("values + S", 10, None),
        ("values. S", 9, None),
        ("values", 6, None),
        ("", 0, None),
        ("values.", 20, None),
    ] {
        assert_eq!(
            member_completion_range(source, cursor),
            expected,
            "{source}"
        );
    }
}

#[test]
fn member_completions_recompute_after_sequential_changes() {
    for (extension, function, receiver) in [
        ("script", "function", "Other"),
        ("reds", "func", "ref<Other>"),
    ] {
        let (temp, mut server, ctx, _receiver) = fixture();
        let path = temp.path().join(format!("members.{extension}"));
        let uri = ctx.uri(&path).unwrap();
        let mut buffers = crate::buffers::Buffers::default();
        buffers.open(uri.clone(), String::new(), 0);
        let mut previous = String::new();
        for (index, prefix) in ["", "S", "Si", "é", "é界", "S"].into_iter().enumerate() {
            let text = format!(
                "class Other {{ public {function} Size() -> String {{ return \"custom\"; }} }} \
                     {function} Test(values: {receiver}) {{ let text: String = \"😀é\"; values.{prefix}; }}"
            );
            let change = if index == 0 {
                lsp::TextDocumentContentChangeEvent {
                    range: None,
                    range_length: None,
                    text: text.clone(),
                }
            } else {
                let start = previous.rfind('.').unwrap() + 1;
                let end = previous.rfind(';').unwrap();
                lsp::TextDocumentContentChangeEvent {
                    range: Some(lsp::Range::new(
                        crate::positions::position(&previous, start as u32).unwrap(),
                        crate::positions::position(&previous, end as u32).unwrap(),
                    )),
                    range_length: None,
                    text: prefix.into(),
                }
            };
            assert!(buffers.change(&uri, index as i32 + 1, vec![change]));
            let buffer = buffers.get(&uri).unwrap();
            assert_eq!(buffer.contents().to_string(), text);
            previous.clone_from(&text);
            server
                .document_changed(path.clone(), Some(buffer), &ctx)
                .unwrap();
            let pos = (text.rfind('.').unwrap() + 1 + prefix.len()) as u32;
            let response = server
                .completion_at(
                    CodeLocation::new(Document::new(path.clone(), buffer), pos),
                    &ctx,
                )
                .unwrap();
            let lsp::CompletionResponse::Array(items) = &*response else {
                panic!("expected completion items");
            };
            assert_eq!(items.len(), 1, "{extension}: {prefix}");
            assert_eq!(items[0].label, "Size");
            assert_eq!(items[0].detail.as_deref(), Some("() -> String"));
            server.workspace_snapshot.with_sources(|sources| {
                assert_eq!(
                    sources
                        .files()
                        .find(|(_, file)| file.path() == dialect::identity(&path))
                        .unwrap()
                        .1
                        .source(),
                    text
                );
            });
        }
    }
}

/// A speculative query lowers only the function enclosing the cursor, so a
/// completion must still resolve a receiver type declared in another file
/// even when an unrelated function precedes the queried one.
#[test]
fn member_completion_resolves_a_cross_file_receiver_in_a_later_function() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let other = temp.path().join("other.reds");
    fs::write(
        &other,
        "public class Other { public func Size() -> String { return \"x\"; } }",
    )
    .unwrap();
    server.files_changed(vec![other], &ctx).unwrap();
    let path = temp.path().join("members.reds");
    let text = "public func Unrelated() -> Int32 { return 0; }\n\
                    public func Test(values: ref<Other>) { values.Si; }";
    let response = dot_completions(&mut server, &ctx, &path, text, 1);
    let lsp::CompletionResponse::Array(items) = &*response else {
        panic!("expected completion items");
    };
    assert_eq!(items.len(), 1);
    assert_eq!(items[0].label, "Size");
}

#[test]
fn member_completions_specialize_generic_receiver_methods() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("generic_members.reds");
    let text = "public class Box<T> { public let value: T; public func Get() -> T { return this.value; } public func Replace(replacement: T) -> T { return replacement; } } public func Test(box: Box<Int32>) { box.; }";
    let buffers = open(&mut server, &ctx, &path, text, 1);
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    let pos = (text.rfind("box.").unwrap() + "box.".len()) as u32;
    let response = server
        .completion_at(
            CodeLocation::new(Document::new(path.clone(), buffer), pos),
            &ctx,
        )
        .unwrap();
    let lsp::CompletionResponse::Array(items) = &*response else {
        panic!("expected completion items");
    };
    let get = items
        .iter()
        .find(|item| item.label == "Get")
        .expect("Get completion");
    assert_eq!(
        get.detail.as_deref(),
        Some("() -> Int32"),
        "{:?}",
        get.detail
    );
    let replace = items
        .iter()
        .find(|item| item.label == "Replace")
        .expect("Replace completion");
    assert_eq!(
        replace.detail.as_deref(),
        Some("(replacement: Int32) -> Int32"),
        "{:?}",
        replace.detail
    );
    assert!(
        items
            .iter()
            .all(|item| !item.detail.as_deref().unwrap_or("").contains("-> T")),
        "{:?}",
        items.iter().map(|item| &item.detail).collect::<Vec<_>>()
    );
}

#[test]
fn member_completions_specialize_generic_receiver_fields() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("generic_fields.reds");
    let text = "public class Box<T> { public let value: T; } public class Derived<T> extends Box<array<T>> {} public func Test(box: Box<Int32>, derived: Derived<Int32>) { box.; derived.; }";
    let buffers = open(&mut server, &ctx, &path, text, 1);
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    for (receiver, expected) in [("box.", ": Int32"), ("derived.", ": array<Int32>")] {
        let pos = (text.rfind(receiver).unwrap() + receiver.len()) as u32;
        let response = server
            .completion_at(
                CodeLocation::new(Document::new(path.clone(), buffer), pos),
                &ctx,
            )
            .unwrap();
        let lsp::CompletionResponse::Array(items) = &*response else {
            panic!("expected completion items");
        };
        let value = items
            .iter()
            .find(|item| item.label == "value")
            .expect("value completion");
        assert_eq!(value.detail.as_deref(), Some(expected), "{receiver}");
    }
}

#[test]
fn member_completions_specialize_non_generic_subclass_of_generic_base() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("generic_base.reds");
    let text = "public class Box<T> { public let value: T; public func Get() -> T { return this.value; } } public class IntBox extends Box<Int32> {} public func Test(box: IntBox) { box.; }";
    let buffers = open(&mut server, &ctx, &path, text, 1);
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    let pos = (text.rfind("box.").unwrap() + "box.".len()) as u32;
    let response = server
        .completion_at(
            CodeLocation::new(Document::new(path.clone(), buffer), pos),
            &ctx,
        )
        .unwrap();
    let lsp::CompletionResponse::Array(items) = &*response else {
        panic!("expected completion items");
    };
    let value = items
        .iter()
        .find(|item| item.label == "value")
        .expect("value completion");
    assert_eq!(
        value.detail.as_deref(),
        Some(": Int32"),
        "{:?}",
        value.detail
    );
    let get = items
        .iter()
        .find(|item| item.label == "Get")
        .expect("Get completion");
    assert_eq!(
        get.detail.as_deref(),
        Some("() -> Int32"),
        "{:?}",
        get.detail
    );
}

#[test]
fn redmod_member_completion_recovers_missing_terminators() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("incomplete.script");
    for (index, statement) in [
        "values.",
        "values.Si",
        "values.é界",
        "values.;",
        "Use(values.)",
        "Use(values.);",
        "Use(values.) // trailing comment\n",
        "Use(values.) /* nested /* comment */ é */",
        "Use(values. /* comment */)",
        "Use(values. // comment\r)",
        "Use(values. // comment\u{2028})",
        "Use(Identity(values.))",
        "values.child.",
        "items[0].",
        "let result: Other; result = values.",
        "values. // trailing comment\n",
        "let result: Other = values.",
    ]
    .into_iter()
    .enumerate()
    {
        let text = format!(
            "class Other {{ public var child: Other; \
                     public function Size() -> String {{ return \"custom\"; }} }} \
                 function Use(value: Other) {{}} \
                 function Identity(value: Other) -> Other {{ return value; }} \
                 function Test(values: Other) {{ let items: array<Other>; {statement} }}"
        );
        let response = dot_completions(&mut server, &ctx, &path, &text, index as i32 + 1);
        let lsp::CompletionResponse::Array(items) = &*response else {
            panic!("expected completion items");
        };
        assert!(
            items.iter().any(|item| item.label == "Size"),
            "{statement}: {items:?}"
        );
        server.workspace_snapshot.with_sources(|sources| {
            assert_eq!(
                sources
                    .files()
                    .find(|(_, file)| file.path() == dialect::identity(&path))
                    .unwrap()
                    .1
                    .source(),
                text,
            );
        });
    }
}

#[test]
fn completion_terminator_repair_is_local_and_strict() {
    for (statement, expected) in [
        ("values.", true),
        ("values.;", false),
        ("Use(values.)", true),
        ("Use(items[values.])", true),
        ("Use(values.,", false),
        ("values. +", false),
        ("values.; other", false),
        ("other values.", false),
        ("values. other", false),
        ("values.\nlet other: Int32 = 1", false),
        ("values. /* unterminated", false),
        ("new Other().", false),
    ] {
        let mut source = format!("function Test(values: Int32) {{ {statement} }}");
        let dot = source.find('.').unwrap();
        let member = member_completion_range(&source, dot as u32 + 1).unwrap();
        source.replace_range(member.clone(), &" ".repeat(member.len()));
        let original = source.clone();
        assert_eq!(
            repair_completion_terminator(&mut source, member),
            expected,
            "{statement}"
        );
        if !expected {
            assert_eq!(
                source, original,
                "failed repairs must not modify the source"
            );
        }
    }
}

#[test]
fn redmod_array_completion_recovers_missing_terminator() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("arrays.script");
    let text = "function Test(values: array<String>) { values.Si }";
    let response = dot_completions(&mut server, &ctx, &path, text, 1);
    let lsp::CompletionResponse::Array(items) = &*response else {
        panic!("expected completion items");
    };
    let last = items.iter().find(|item| item.label == "Last").unwrap();
    assert_eq!(last.detail.as_deref(), Some("() -> String"));
}

#[test]
fn prefixed_array_completions_use_the_current_receiver_type() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("arrays.script");
    let uri = ctx.uri(&path).unwrap();
    let mut buffers = crate::buffers::Buffers::default();
    buffers.open(uri.clone(), String::new(), 0);
    for (index, (typ, prefix, expected)) in [
        ("array<Int32>", "", Some("() -> Int32")),
        ("array<Int32>", "S", Some("() -> Int32")),
        ("array<String>", "Si", Some("() -> String")),
        ("array<String>", "é", Some("() -> String")),
        ("Int32", "S", None),
    ]
    .into_iter()
    .enumerate()
    {
        let text = format!("function Test(values: {typ}) {{ values.{prefix}; }}");
        assert!(buffers.change(
            &uri,
            index as i32 + 1,
            vec![lsp::TextDocumentContentChangeEvent {
                range: None,
                range_length: None,
                text: text.clone(),
            }]
        ));
        let buffer = buffers.get(&uri).unwrap();
        server
            .document_changed(path.clone(), Some(buffer), &ctx)
            .unwrap();
        let pos = (text.rfind('.').unwrap() + 1 + prefix.len()) as u32;
        let response = server
            .completion_at(
                CodeLocation::new(Document::new(path.clone(), buffer), pos),
                &ctx,
            )
            .unwrap();
        let lsp::CompletionResponse::Array(items) = &*response else {
            panic!("expected completion items");
        };
        if let Some(expected) = expected {
            let last = items.iter().find(|item| item.label == "Last").unwrap();
            assert_eq!(last.detail.as_deref(), Some(expected));
        } else {
            assert!(items.is_empty(), "stale receiver completions: {items:?}");
        }
    }
}

#[test]
fn redmod_array_dot_completion_uses_shared_descriptors_and_typed_boot_signatures() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("arrays.script");
    for (version, element) in [(1, "Int32"), (2, "String")] {
        let text = format!("function Test(values: array<{element}>) {{ values.; }}");
        let response = dot_completions(&mut server, &ctx, &path, &text, version);
        let lsp::CompletionResponse::Array(items) = &*response else {
            panic!("expected completion items");
        };
        let mut expected: Vec<_> = redscript_redmod_adapter::array_operations()
            .iter()
            .map(|operation| operation.name)
            .collect();
        let mut labels: Vec<_> = items.iter().map(|item| item.label.as_str()).collect();
        expected.sort();
        labels.sort();
        assert_eq!(labels, expected);
        let size = items.iter().find(|item| item.label == "Size").unwrap();
        assert_eq!(size.detail.as_deref(), Some("() -> Int32"));
        assert_eq!(size.insert_text.as_deref(), Some("Size()"));
        let push = items.iter().find(|item| item.label == "PushBack").unwrap();
        assert_eq!(push.detail, Some(format!("(elem: {element}) -> Void")));
        assert_eq!(push.insert_text.as_deref(), Some("PushBack(${1:elem})"));
        assert_eq!(push.kind, Some(lsp::CompletionItemKind::METHOD));
        assert_eq!(
            push.insert_text_format,
            Some(lsp::InsertTextFormat::SNIPPET)
        );
        assert!(push.documentation.is_some());
        let last = items.iter().find(|item| item.label == "Last").unwrap();
        assert_eq!(last.detail, Some(format!("() -> {element}")));
        // Queries and their completion patches never become active snapshots.
        assert_eq!(server.workspace_snapshot.borrow_file_ids().len(), 1);
        assert_eq!(
            server.workspace_snapshot.with_sources(ast::SourceMap::len),
            2
        );
    }
}

#[test]
fn completion_resolve_restores_deferred_documentation() {
    let (temp, mut server, mut ctx, _receiver) = fixture();
    ctx.set_presentation_capabilities(
        &serde_json::from_value(serde_json::json!({
            "textDocument": {"completion": {"completionItem": {
                "snippetSupport": true,
                "labelDetailsSupport": true,
                "documentationFormat": ["markdown"],
                "resolveSupport": {"properties": ["documentation"]},
            }}},
        }))
        .unwrap(),
    );
    assert!(ctx.supports_lazy_completion_documentation());
    let path = temp.path().join("arrays.script");
    let text = "function Test(values: array<String>) { values.; }";
    let response = dot_completions(&mut server, &ctx, &path, text, 1);
    let lsp::CompletionResponse::Array(items) = &*response else {
        panic!("expected completion items");
    };
    let push = items.iter().find(|item| item.label == "PushBack").unwrap();
    assert!(
        push.documentation.is_none(),
        "documentation should be deferred: {push:?}"
    );
    let data = push.data.clone().expect("deferred doc payload");
    assert!(
        data.get("generation")
            .and_then(serde_json::Value::as_u64)
            .is_some_and(|generation| generation >= 1),
        "deferred generation must not collide with zero: {data}"
    );
    assert!(data.get("id").and_then(serde_json::Value::as_u64).is_some());

    let resolved = server.completion_resolve(push.clone(), &ctx).unwrap();
    assert!(resolved.documentation.is_some());
    assert!(resolved.data.is_none(), "resolve must consume the payload");

    // A non-lazy cached response has no deferred docs and must not match a
    // client-supplied zero generation.
    let (plain_ctx, _receiver) = test_context();
    let plain = dot_completions(
        &mut server,
        &plain_ctx,
        &path,
        "function Test(values: array<Int32>) { values.; }",
        3,
    );
    {
        let cache = server.completion_cache();
        let cached = cache.as_ref().expect("completion cache");
        assert_eq!(cached.generation, None);
        assert!(cached.docs.is_empty());
    }
    let item_without_data = {
        let lsp::CompletionResponse::Array(items) = &*plain else {
            panic!("expected completion items");
        };
        let mut item = items
            .iter()
            .find(|item| item.label == "PushBack")
            .unwrap()
            .clone();
        item.documentation = None;
        item.data = Some(serde_json::json!({ "generation": 0, "id": 0 }));
        item
    };
    assert!(
        server
            .completion_resolve(item_without_data, &plain_ctx)
            .unwrap()
            .documentation
            .is_none()
    );

    // A resolve against a superseded response must not attach stale docs.
    let text = "function Test(values: array<Float>) { values.; }";
    dot_completions(&mut server, &ctx, &path, text, 4);
    {
        let cache = server.completion_cache();
        let cached = cache.as_ref().expect("completion cache");
        assert!(
            cached.generation.is_some_and(|generation| generation > 1),
            "superseding response should have a fresh generation"
        );
        assert!(!cached.docs.is_empty());
    }
    let stale = server.completion_resolve(push.clone(), &ctx).unwrap();
    assert!(stale.documentation.is_none());
}

/// A resolve only consumes this server's own deferred-documentation payload:
/// data attached by the client or a proxy is preserved and never replaced.
#[test]
fn completion_resolve_preserves_foreign_data() {
    let (_temp, server, ctx, _receiver) = fixture();
    let data = serde_json::json!({ "foreign": true });
    let item = lsp::CompletionItem {
        label: "PushBack".to_owned(),
        data: Some(data.clone()),
        ..Default::default()
    };
    let resolved = server.completion_resolve(item, &ctx).unwrap();
    assert!(resolved.documentation.is_none());
    assert_eq!(resolved.data, Some(data));
}

/// Prints end-to-end member-completion latency for a multi-file workspace.
///
/// Run explicitly with
/// `cargo test --bin redscript-ide -- --ignored completion_latency`.
#[test]
#[ignore = "timing benchmark; run explicitly"]
fn completion_latency_benchmark() {
    use std::time::Instant;

    let (temp, mut server, ctx, _receiver) = fixture();
    // A workspace large enough that parsing and lowering dominate a cold
    // speculative query.
    for index in 0..30 {
        let path = temp.path().join(format!("mod{index}.reds"));
        let text = format!(
            "public class Host{index} {{ public func Value() -> Int32 {{ return {index}; }} }}"
        );
        fs::write(&path, text).unwrap();
    }
    let path = temp.path().join("bench.reds");
    let text = "public class Bench { public func Value() -> Int32 { return 1; } } \
                    public func Test(host: ref<Bench>) { host.Val; }";
    let buffers = open(&mut server, &ctx, &path, text, 1);
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    let loc = CodeLocation::new(
        Document::new(path.clone(), buffer),
        text.rfind("; }").unwrap() as u32,
    );

    let mut samples = Vec::new();
    for _ in 0..20 {
        // Force the cold speculative path, as typing `.` does.
        server.completion_cache.lock().unwrap().take();
        let started = Instant::now();
        server.completion_at(loc.clone(), &ctx).unwrap();
        samples.push(started.elapsed().as_secs_f64() * 1000.0);
    }
    samples.sort_by(f64::total_cmp);
    eprintln!(
        "completion latency: n={} p50={:.3}ms p95={:.3}ms min={:.3}ms max={:.3}ms",
        samples.len(),
        samples[samples.len() / 2],
        samples[(samples.len() * 95 / 100).min(samples.len() - 1)],
        samples[0],
        samples[samples.len() - 1],
    );
}

#[test]
fn redmod_array_completion_is_not_offered_in_community_sources() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let community = temp.path().join("community.reds");
    let response = dot_completions(
        &mut server,
        &ctx,
        &community,
        "func Test(values: array<Int32>) { values.; }",
        1,
    );
    assert!(matches!(&*response, lsp::CompletionResponse::Array(items) if items.is_empty()));
}
