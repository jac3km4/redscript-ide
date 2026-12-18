use super::*;
use crate::test_support::{drain_diagnostics, drain_logs};

#[test]
fn superseded_checks_skip_the_filesystem_scan() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("saved.reds");
    fs::write(&path, "public class Saved {}").unwrap();
    let generation = server.generation;

    assert!(
        server
            .check_cancellable(path.clone(), &ctx, &|| true)
            .unwrap()
            .is_none()
    );
    assert_eq!(
        server.generation, generation,
        "an aborted check must not rebuild the snapshot"
    );

    assert!(
        server
            .check_cancellable(path, &ctx, &|| false)
            .unwrap()
            .is_some()
    );
    assert_eq!(server.generation, generation.wrapping_add(1));
}

#[test]
fn hover_reuses_analysis_and_edits_replace_it() {
    let (temp, mut server, ctx, receiver) = fixture();
    let path = temp.path().join("hover.reds");
    for (version, typ, value) in [(1, "Int32", "1"), (2, "Bool", "true")] {
        let text =
            format!("public func Test() -> {typ} {{ let value: {typ} = {value}; return value; }}");
        let buffers = open(&mut server, &ctx, &path, &text, version);
        let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
        let loc = CodeLocation::new(
            Document::new(path.clone(), buffer),
            text.rfind("value").unwrap() as u32 + 1,
        );
        let unit_address = server
            .workspace_snapshot
            .with(|cache| &cache.analysis.unit as *const _ as usize);
        for _ in 0..2 {
            let hover = server.hover_at(loc.clone(), &ctx).unwrap().unwrap();
            let lsp::HoverContents::Markup(contents) = hover.contents else {
                panic!("expected markup hover");
            };
            assert!(contents.value.contains(typ), "{}", contents.value);
            assert_eq!(
                server
                    .workspace_snapshot
                    .with(|cache| &cache.analysis.unit as *const _ as usize),
                unit_address,
            );
        }
    }
    let logs = drain_logs(&receiver);
    assert_eq!(
        logs.iter()
            .filter(|log| log.message == "Query analysis=reused active snapshot")
            .count(),
        4,
    );
    assert!(
        !logs
            .iter()
            .any(|log| log.message == "Query analysis=speculative snapshot")
    );
}

#[test]
fn implicit_redmod_members_keep_hover_and_definition_targets() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("implicit.script");
    let text = "class Host { var value: Int32; function Value(): Int32 { return 1; } function Read(): Int32 { return value; } function Run(): Int32 { return Value(); } function Nested(): Int32 { if (true) { return value; } return Value(); } function Explicit(): Int32 { if (true) { return this.value; } return this.Value(); } }";
    let buffers = open(&mut server, &ctx, &path, text, 1);
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    for (name, heading) in [("value", "### Field"), ("Value", "### Signature")] {
        let declaration = text.find(name).unwrap() as u32;
        for (usage, _) in text.match_indices(name).skip(1) {
            for offset in 1..=name.len() as u32 {
                let loc =
                    CodeLocation::new(Document::new(path.clone(), buffer), usage as u32 + offset);
                let check = |at: ExprAt<'_, '_>| {
                    let span = at.definition_span().unwrap_or_else(|| {
                        panic!(
                            "missing definition for {name} at {usage}+{offset}: {:?}",
                            at.expr()
                        )
                    });
                    assert!(span.contains(declaration));
                    let hover = at.display().to_string();
                    assert!(hover.contains(heading), "{hover}");
                    assert!(hover.contains("Int32"), "{hover}");
                    Ok(())
                };
                server.expr_at(loc.clone(), check, &ctx).unwrap();
                let pos = loc.pos() as usize;
                server
                    .expr_at_with(loc, Some(pos..pos), None, check, &ctx)
                    .unwrap();
            }
        }
    }
    for (usage, _) in text.match_indices("this") {
        let loc = CodeLocation::new(Document::new(path.clone(), buffer), usage as u32 + 1);
        let check = |at: ExprAt<'_, '_>| {
            assert!(matches!(
                at.expr(),
                Some(ir::Expr::Local(ir::Local::This, _))
            ));
            assert!(at.display().to_string().contains("### Type"));
            Ok(())
        };
        server.expr_at(loc.clone(), check, &ctx).unwrap();
        let pos = loc.pos() as usize;
        server
            .expr_at_with(loc, Some(pos..pos), None, check, &ctx)
            .unwrap();
    }
}

#[test]
fn override_metadata_survives_live_and_speculative_snapshots() {
    let (temp, mut server, ctx, receiver) = fixture();
    let base = temp.path().join("base.reds");
    let _base = open(
        &mut server,
        &ctx,
        &base,
        "public class Base { public func F(x: Int32) {} }",
        1,
    );
    let path = temp.path().join("child.script");
    let text = "class Child extends Base { public override function F(x: Int32 ) {} }";
    let buffers = open(&mut server, &ctx, &path, text, 2);
    server
        .with_workspace_analysis(|_, _, diagnostics, _| {
            assert!(diagnostics.is_empty(), "{diagnostics:?}");
            Ok(())
        })
        .unwrap();
    server.workspace_snapshot.with(|cache| {
        let id = cache.file_ids[&dialect::identity(&path)];
        let (_, crate::dialect::ParsedModule::Redmod(parsed)) = cache
            .analysis
            .parsed
            .modules
            .iter()
            .find(|(file, _)| *file == id)
            .unwrap()
        else {
            panic!("expected REDmod metadata");
        };
        assert_eq!(parsed.overrides.len(), 1);
    });
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    let loc = CodeLocation::new(
        Document::new(path.clone(), buffer),
        text.find("Int32").unwrap() as u32 + 5,
    );
    server
        .patched_expr_at(
            loc,
            |at| {
                assert_eq!(
                    at.named_type().map(|typ| typ.as_str()).as_deref(),
                    Some("Int32")
                );
                Ok(())
            },
            &ctx,
        )
        .unwrap();
    receiver.try_iter().for_each(drop);
    let _buffers = open(
        &mut server,
        &ctx,
        &path,
        "class Child extends Base { public function F(x: Int32) {} }",
        3,
    );
    server
        .with_workspace_analysis(|_, _, diagnostics, _| {
            assert!(
                diagnostics.iter().any(|diag| {
                    diag.to_string()
                        == redscript_redmod_adapter::SemanticError::MissingOverride.to_string()
                }),
                "{diagnostics:?}"
            );
            Ok(())
        })
        .unwrap();
    check_and_publish(&mut server, path.clone(), &ctx);
    let publications = drain_diagnostics(&receiver);
    assert!(publications.iter().any(|params| {
        params.version == Some(3)
            && params.diagnostics.iter().any(|diag| {
                diag.code == Some(lsp::NumberOrString::String("REDMOD_SEMANTICS".into()))
                    && diag.severity == Some(lsp::DiagnosticSeverity::ERROR)
                    && diag.source.as_deref() == Some("redscript")
                    && diag.message
                        == redscript_redmod_adapter::SemanticError::MissingOverride.to_string()
            })
    }));
    let _buffers = open(
        &mut server,
        &ctx,
        &path,
        "class Child extends Base { public override function F(x: Bool) {} }",
        4,
    );
    server
        .with_workspace_analysis(|_, _, diagnostics, _| {
            assert!(
                diagnostics.iter().any(|diag| {
                    diag.to_string()
                        == redscript_redmod_adapter::SemanticError::OverrideWithoutBase.to_string()
                }),
                "{diagnostics:?}"
            );
            Ok(())
        })
        .unwrap();
}

#[test]
fn native_for_navigation_and_hover_survive_live_and_speculative_analysis() {
    assert_native_loop_queries(
        "function Run() {\n    for (Init(); Condition(); Step()) {\n        Body();\n        continue;\n    }\n}",
        &["Init", "Condition", "Step", "Body"],
    );
}

#[test]
fn native_do_while_navigation_and_hover_survive_live_and_speculative_analysis() {
    assert_native_loop_queries(
        "function Run() {\n    do {\n        Body();\n        continue;\n    } while (Condition());\n}",
        &["Body", "Condition"],
    );
}

#[test]
fn local_and_field_bindings_shadow_type_names_in_hover_and_definition() {
    let (temp, mut server, ctx, _receiver) = fixture();
    let path = temp.path().join("shadow.script");
    let text = "class Value {}\nclass Owner {\n    var Value: Int32;\n    function Read(): Int32 { return Value; }\n    function Test(): Int32 {\n        let Value: Int32 = 1;\n        return Value;\n    }\n}\n";
    let buffers = open(&mut server, &ctx, &path, text, 1);
    let buffer = buffers.get(&ctx.uri(&path).unwrap()).unwrap();
    let line_of = |index: usize| text[..index].bytes().filter(|byte| *byte == b'\n').count() as u32;
    let values: Vec<usize> = text
        .match_indices("Value")
        .map(|(index, _)| index)
        .collect();
    assert_eq!(values.len(), 5, "unexpected Value occurrences");
    // Occurrences: class name, field declaration, field usage, local
    // declaration, local usage.
    for (usage, declaration) in [(values[2], values[1]), (values[4], values[3])] {
        let loc = CodeLocation::new(Document::new(path.clone(), buffer), (usage + 1) as u32);
        let hover = server.hover_at(loc.clone(), &ctx).unwrap().unwrap();
        let lsp::HoverContents::Markup(contents) = hover.contents else {
            panic!("expected markup hover");
        };
        assert!(
            !contents.value.contains("### Symbol"),
            "shadowed type leaked into hover: {}",
            contents.value
        );
        let lsp::GotoDefinitionResponse::Array(locations) =
            server.definition_at(loc, &ctx).unwrap()
        else {
            panic!("expected definition locations");
        };
        assert_eq!(locations.len(), 1);
        assert_eq!(
            locations[0].range.start.line,
            line_of(declaration),
            "definition for usage at {usage}"
        );
    }
}
