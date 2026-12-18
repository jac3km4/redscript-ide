use std::collections::BTreeMap;
use std::fmt;
use std::path::PathBuf;

use hashbrown::HashMap;
use lsp_types as lsp;
use redscript_code_edit::{CodeEdit, TextEdit};
use redscript_compiler_api::ast::Span;
use redscript_compiler_api::{Diagnostic, LowerError, LoweredCompilationUnit, Symbols, ast};
use serde::{Deserialize, Serialize};

use crate::dialect::Dialect;
use crate::positions::span_range;
use crate::server::LspContext;
use crate::workspace::content_hash;

pub(crate) type FixMap = HashMap<PathBuf, BTreeMap<(u32, u32), Vec<Fix>>>;

/// Serde helpers that carry a source hash as hexadecimal text.
///
/// LSP clients keep `CodeAction.data` as parsed JSON, and most JSON
/// implementations represent numbers as IEEE 754 doubles. Values above `2^53`
/// are rounded, so a `u64` hash would come back altered from `codeAction/resolve`
/// and every "fix one" action would be treated as stale. Text keeps all 64 bits.
mod source_hash {
    use std::fmt;

    use serde::de::{Error, Visitor};
    use serde::{Deserializer, Serializer};

    pub(super) fn serialize<S: Serializer>(hash: &u64, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(&format!("{hash:016x}"))
    }

    pub(super) fn deserialize<'de, D: Deserializer<'de>>(deserializer: D) -> Result<u64, D::Error> {
        struct HashVisitor;

        impl Visitor<'_> for HashVisitor {
            type Value = u64;

            fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
                formatter.write_str("a hexadecimal source hash")
            }

            fn visit_str<E: Error>(self, value: &str) -> Result<Self::Value, E> {
                u64::from_str_radix(value, 16).map_err(E::custom)
            }
        }

        deserializer.deserialize_str(HashVisitor)
    }
}

pub(crate) fn generate_fix<'ctx>(
    diag: &Diagnostic<'ctx>,
    diag_file: &ast::File,
    unit: Option<&LoweredCompilationUnit<'ctx>>,
    symbols: &Symbols<'ctx>,
    sources: &'ctx ast::SourceMap,
    ctx: &LspContext,
) -> Option<Fix> {
    if let Some(fix) = generate_ide_fix(diag, diag_file, unit, ctx) {
        return Some(fix);
    }
    let code_edit = CodeEdit::from_diagnostic(diag)
        .or_else(|| private_import_code_edit(diag, diag_file, symbols))?;
    let target_name = match &code_edit {
        CodeEdit::FixStructNewConstructor(type_id, _) | CodeEdit::MakeTypePublic(type_id) => {
            Some(type_id.simple_name().into_owned())
        }
        CodeEdit::MakeMethodPublic(method_id) => symbols
            .get_method(*method_id)
            .map(|(name, _)| name.to_owned()),
        CodeEdit::MakeFieldPublic(field_id) => symbols
            .get_field(*field_id)
            .map(|(name, _)| name.to_owned()),
    };
    let edit = TextEdit::from_code_edit(&code_edit, symbols, sources).ok()?;
    let file = sources.get(edit.file)?;
    if Dialect::of(file.path()) != Some(Dialect::Community) {
        return None;
    }
    let edit_range = span_range(Span::new(edit.start as _, edit.end as _, edit.file), file)?;
    Some(Fix {
        kind: FixKind::from(&code_edit),
        target_name,
        diagnostic_range: span_range(diag.span(), diag_file),
        diagnostic_code: Some(diag.code().into()),
        uri: ctx.uri(file.path()).ok()?,
        edit: lsp::TextEdit::new(edit_range, edit.content.to_string()),
        expected_source_hash: content_hash(file.source().as_bytes()),
    })
}

fn private_import_code_edit<'ctx>(
    diag: &Diagnostic<'ctx>,
    diag_file: &ast::File,
    symbols: &Symbols<'ctx>,
) -> Option<CodeEdit<'ctx>> {
    let Diagnostic::ImportIsPrivate(name, span) = diag else {
        return None;
    };
    let raw = diag_file
        .source()
        .get(span.start as usize..span.end as usize)?
        .trim();
    let rest = raw
        .strip_prefix("import")?
        .trim_start()
        .trim_end_matches(';')
        .trim();
    let compact: String = rest.chars().filter(|ch| !ch.is_whitespace()).collect();
    let qualified = if let Some(prefix) = compact.strip_suffix(".*") {
        format!("{prefix}.{name}")
    } else if let Some((prefix, _)) = compact.split_once(".{") {
        format!("{prefix}.{name}")
    } else if compact == *name || compact.ends_with(&format!(".{name}")) {
        compact
    } else {
        return None;
    };
    let (type_id, _) = symbols
        .types()
        .find(|(id, def)| id.as_str() == qualified && def.span().is_some())?;
    Some(CodeEdit::MakeTypePublic(type_id))
}

fn generate_ide_fix<'ctx>(
    diag: &Diagnostic<'ctx>,
    diag_file: &ast::File,
    unit: Option<&LoweredCompilationUnit<'ctx>>,
    ctx: &LspContext,
) -> Option<Fix> {
    if Dialect::of(diag_file.path()) != Some(Dialect::Community) {
        return None;
    }
    let source = diag_file.source();
    let (kind, target_name, edit_span, replacement) = match diag {
        Diagnostic::LoweringError(LowerError::DeprecatedNameOf(span)) => {
            let slice = source.get(span.start as usize..span.end as usize)?;
            let inner = slice
                .strip_prefix("NameOf")?
                .trim_start()
                .strip_prefix('(')?
                .strip_suffix(')')?
                .trim();
            if !is_ascii_ident(inner) {
                return None;
            }
            (
                FixKind::ReplaceDeprecatedNameOf,
                Some(inner.to_owned()),
                *span,
                format!("NameOf<{inner}>()"),
            )
        }
        Diagnostic::LoweringError(LowerError::CallingBaseStaticMethod {
            type_id,
            name,
            span,
        }) => {
            let base_name = type_id.simple_name();
            let in_scope = if let Some(unit) = unit {
                unit.scopes
                    .get(&span.file)
                    .and_then(|scope| scope.get(&*base_name))
                    .is_some_and(|type_ref| type_ref.id() == Some(*type_id))
            } else {
                type_id.as_str() == base_name
            };
            if !in_scope {
                return None;
            }
            let slice = source.get(span.start as usize..span.end as usize)?;
            let receiver_len = slice
                .bytes()
                .take_while(|b| b.is_ascii_alphanumeric() || *b == b'_')
                .count();
            if receiver_len == 0 || !is_ascii_ident(&slice[..receiver_len]) {
                return None;
            }
            let after_dot = slice[receiver_len..]
                .trim_start()
                .strip_prefix('.')?
                .trim_start();
            let after_method = after_dot.strip_prefix(*name)?.trim_start();
            if !after_method.starts_with(['(', '<']) {
                return None;
            }
            let receiver_span = Span::new(
                span.start,
                span.start.checked_add(u32::try_from(receiver_len).ok()?)?,
                span.file,
            );
            (
                FixKind::QualifyBaseStaticMethod,
                Some(format!("{base_name}.{name}")),
                receiver_span,
                base_name.into_owned(),
            )
        }
        _ => return None,
    };
    let edit_range = span_range(edit_span, diag_file)?;
    Some(Fix {
        kind,
        target_name,
        diagnostic_range: span_range(diag.span(), diag_file),
        diagnostic_code: Some(diag.code().into()),
        uri: ctx.uri(diag_file.path()).ok()?,
        edit: lsp::TextEdit::new(edit_range, replacement),
        expected_source_hash: content_hash(source.as_bytes()),
    })
}

fn is_ascii_ident(text: &str) -> bool {
    let mut chars = text.chars();
    chars
        .next()
        .is_some_and(|ch| ch.is_ascii_alphabetic() || ch == '_')
        && chars.all(|ch| ch.is_ascii_alphanumeric() || ch == '_')
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) enum FixScope {
    Workspace(PathBuf),
    Standalone(PathBuf),
}

#[derive(Debug, Serialize, Deserialize)]
pub(crate) enum FixRequest {
    FixOne(Box<Fix>),
    FixAll(FixKind, FixScope),
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct Fix {
    pub(crate) kind: FixKind,
    #[serde(default)]
    pub(crate) target_name: Option<String>,
    #[serde(default)]
    pub(crate) diagnostic_range: Option<lsp::Range>,
    #[serde(default)]
    pub(crate) diagnostic_code: Option<String>,
    pub(crate) uri: lsp::Uri,
    pub(crate) edit: lsp::TextEdit,
    /// Hash of the source the fix was computed against, used to reject stale
    /// fixes without retaining a copy of the whole file.
    ///
    /// Serialized as a hexadecimal string; see [`source_hash`].
    #[serde(with = "source_hash")]
    pub(crate) expected_source_hash: u64,
}

impl Fix {
    pub(crate) fn title(&self) -> String {
        let Some(name) = &self.target_name else {
            return self.kind.to_string();
        };
        match self.kind {
            FixKind::FixStructNewConstructor => {
                format!("Fix by using `{name}` struct constructor")
            }
            FixKind::MakeMethodPublic => format!("Make method `{name}` public"),
            FixKind::MakeFieldPublic => format!("Make field `{name}` public"),
            FixKind::MakeTypePublic => format!("Make type `{name}` public"),
            FixKind::ReplaceDeprecatedNameOf => format!("Replace with `NameOf<{name}>()`"),
            FixKind::QualifyBaseStaticMethod => format!("Qualify static call as `{name}`"),
        }
    }

    pub(crate) fn matching_diagnostics(
        &self,
        context_diagnostics: &[lsp::Diagnostic],
    ) -> Vec<lsp::Diagnostic> {
        let Some(diag_range) = self.diagnostic_range else {
            return vec![];
        };
        context_diagnostics
            .iter()
            .filter(|diag| {
                diag.range == diag_range
                    && match (&diag.code, &self.diagnostic_code) {
                        (Some(lsp::NumberOrString::String(actual)), Some(expected)) => {
                            actual == expected
                        }
                        (None, None) => true,
                        _ => false,
                    }
            })
            .cloned()
            .collect()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) enum FixKind {
    FixStructNewConstructor,
    MakeMethodPublic,
    MakeFieldPublic,
    MakeTypePublic,
    ReplaceDeprecatedNameOf,
    QualifyBaseStaticMethod,
}

impl From<&CodeEdit<'_>> for FixKind {
    fn from(edit: &CodeEdit<'_>) -> Self {
        match edit {
            CodeEdit::FixStructNewConstructor(_, _) => Self::FixStructNewConstructor,
            CodeEdit::MakeMethodPublic(_) => Self::MakeMethodPublic,
            CodeEdit::MakeFieldPublic(_) => Self::MakeFieldPublic,
            CodeEdit::MakeTypePublic(_) => Self::MakeTypePublic,
        }
    }
}

impl fmt::Display for FixKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::FixStructNewConstructor => write!(f, "Fix by using struct constructor"),
            Self::MakeMethodPublic => write!(f, "Make method public"),
            Self::MakeFieldPublic => write!(f, "Make field public"),
            Self::MakeTypePublic => write!(f, "Make type public"),
            Self::ReplaceDeprecatedNameOf => write!(f, "Replace deprecated NameOf syntax"),
            Self::QualifyBaseStaticMethod => {
                write!(f, "Qualify static method call with declaring type")
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use redscript_compiler_api::SourceMapExt;
    use redscript_compiler_frontend::{DiagnosticReporter, TypeInterner, infer_from_sources};
    use serde_json::json;

    use super::*;

    fn fix_with_hash(expected_source_hash: u64) -> Fix {
        Fix {
            kind: FixKind::MakeFieldPublic,
            target_name: Some("value".into()),
            diagnostic_range: Some(lsp::Range::default()),
            diagnostic_code: Some("CODE".into()),
            uri: "file:///C:/test.reds".parse().unwrap(),
            edit: lsp::TextEdit::new(lsp::Range::default(), "public ".into()),
            expected_source_hash,
        }
    }

    #[test]
    fn source_hash_round_trips_as_hex_above_double_precision() {
        for hash in [0, 1, (1u64 << 53) + 1, 0xdead_beef_cafe_babe, u64::MAX] {
            let fix = fix_with_hash(hash);
            let value = serde_json::to_value(&fix).unwrap();
            assert_eq!(
                value["expected_source_hash"],
                json!(format!("{hash:016x}")),
                "hash {hash:#x}"
            );
            assert_eq!(value["expected_source_hash"].as_str().unwrap().len(), 16);
            let decoded: Fix = serde_json::from_value(value).unwrap();
            assert_eq!(decoded.expected_source_hash, hash);
        }

        for invalid in [json!("not-hex"), json!("0x10"), json!(1), json!(null)] {
            let mut value = serde_json::to_value(fix_with_hash(1)).unwrap();
            value["expected_source_hash"] = invalid;
            assert!(
                serde_json::from_value::<Fix>(value).is_err(),
                "invalid hash must be rejected"
            );
        }
    }

    #[test]
    fn fix_titles_use_target_name_and_fall_back_to_kind() {
        for (kind, with_name, without_name) in [
            (
                FixKind::FixStructNewConstructor,
                "Fix by using `Foo` struct constructor",
                "Fix by using struct constructor",
            ),
            (
                FixKind::MakeMethodPublic,
                "Make method `Foo` public",
                "Make method public",
            ),
            (
                FixKind::MakeFieldPublic,
                "Make field `Foo` public",
                "Make field public",
            ),
            (
                FixKind::MakeTypePublic,
                "Make type `Foo` public",
                "Make type public",
            ),
            (
                FixKind::ReplaceDeprecatedNameOf,
                "Replace with `NameOf<Foo>()`",
                "Replace deprecated NameOf syntax",
            ),
            (
                FixKind::QualifyBaseStaticMethod,
                "Qualify static call as `Foo`",
                "Qualify static method call with declaring type",
            ),
        ] {
            let mut fix = fix_with_hash(1);
            fix.kind = kind;
            fix.target_name = Some("Foo".into());
            assert_eq!(fix.title(), with_name);
            fix.target_name = None;
            assert_eq!(fix.title(), without_name);
        }
    }

    #[test]
    fn matching_diagnostics_require_range_and_identical_code_kind() {
        let range = lsp::Range::new(lsp::Position::new(1, 2), lsp::Position::new(1, 5));
        let other_range = lsp::Range::new(lsp::Position::new(0, 0), lsp::Position::new(0, 1));
        let diagnostic = |range: lsp::Range, code: Option<lsp::NumberOrString>| lsp::Diagnostic {
            range,
            code,
            ..Default::default()
        };
        let string = |code: &str| Some(lsp::NumberOrString::String(code.into()));

        let mut fix = fix_with_hash(1);
        fix.diagnostic_range = Some(range);
        fix.diagnostic_code = Some("CODE".into());
        assert_eq!(
            fix.matching_diagnostics(&[diagnostic(range, string("CODE"))])
                .len(),
            1
        );
        for mismatched in [
            diagnostic(other_range, string("CODE")),
            diagnostic(range, string("OTHER")),
            diagnostic(range, Some(lsp::NumberOrString::Number(1))),
            diagnostic(range, None),
            lsp::Diagnostic::default(),
        ] {
            assert!(fix.matching_diagnostics(&[mismatched]).is_empty());
        }

        fix.diagnostic_range = None;
        assert!(
            fix.matching_diagnostics(&[diagnostic(range, string("CODE"))])
                .is_empty()
        );

        fix.diagnostic_range = Some(range);
        fix.diagnostic_code = None;
        assert_eq!(
            fix.matching_diagnostics(&[diagnostic(range, None)]).len(),
            1
        );
        assert!(
            fix.matching_diagnostics(&[diagnostic(range, string("CODE"))])
                .is_empty()
        );
    }

    #[test]
    fn is_ascii_ident_accepts_only_ascii_identifiers() {
        for valid in ["Foo", "_bar", "a1_b2", "_"] {
            assert!(is_ascii_ident(valid), "{valid}");
        }
        for invalid in ["", "1abc", "a-b", "a b", "café", "a.b"] {
            assert!(!is_ascii_ident(invalid), "{invalid}");
        }
    }

    fn analyze<'ctx>(
        sources: &'ctx ast::SourceMap,
        interner: &'ctx TypeInterner,
        reporter: &mut DiagnosticReporter<'ctx>,
    ) -> (LoweredCompilationUnit<'ctx>, Symbols<'ctx>) {
        sources.populate_boot_lib();
        infer_from_sources(sources, Symbols::with_default_types(), reporter, interner)
    }

    #[test]
    fn generate_fix_covers_ide_and_private_import_diagnostics() {
        let owner_source = "module Other\nclass Hidden {}\npublic class Base { public static func Create() -> Int32 { return 1; } }\npublic class Child extends Base {}\n";
        let caller_source = "import Other.{Hidden, Base, Child}\nfunc Use() -> Int32 {\n  let _n = NameOf(Child);\n  return Child.Create();\n}\n";
        let sources = ast::SourceMap::new();
        sources.push_back("owner.reds", owner_source);
        sources.push_back("caller.reds", caller_source);
        let interner = TypeInterner::default();
        let mut reporter = DiagnosticReporter::default();
        let (unit, symbols) = analyze(&sources, &interner, &mut reporter);
        let diagnostics = reporter.into_reported();

        let (sender, _receiver) = crossbeam_channel::unbounded();
        let ctx = LspContext::new(sender);
        let mut fixes = Vec::new();
        for diag in diagnostics {
            let file = sources.get(diag.span().file).unwrap();
            if let Some(fix) = generate_fix(&diag, file, Some(&unit), &symbols, &sources, &ctx) {
                fixes.push((diag.code(), fix));
            }
        }

        let replace = fixes
            .iter()
            .find(|(_, fix)| fix.kind == FixKind::ReplaceDeprecatedNameOf)
            .map(|(code, fix)| (*code, fix))
            .expect("deprecated NameOf fix");
        assert_eq!(replace.0, "DEPRECATED_SYNTAX");
        assert_eq!(replace.1.target_name.as_deref(), Some("Child"));
        assert_eq!(replace.1.edit.new_text, "NameOf<Child>()");
        assert!(replace.1.uri.as_str().ends_with("/caller.reds"));

        let qualify = fixes
            .iter()
            .find(|(_, fix)| fix.kind == FixKind::QualifyBaseStaticMethod)
            .map(|(code, fix)| (*code, fix))
            .expect("base static method fix");
        assert_eq!(qualify.0, "CALLING_BASE_STATIC_METHOD");
        assert_eq!(qualify.1.target_name.as_deref(), Some("Base.Create"));
        assert_eq!(qualify.1.edit.new_text, "Base");
        assert!(qualify.1.uri.as_str().ends_with("/caller.reds"));

        let make_public = fixes
            .iter()
            .find(|(_, fix)| fix.kind == FixKind::MakeTypePublic)
            .map(|(code, fix)| (*code, fix))
            .expect("private import fix");
        assert_eq!(make_public.0, "PRIVATE_IMPORT");
        assert_eq!(make_public.1.target_name.as_deref(), Some("Hidden"));
        assert!(make_public.1.uri.as_str().ends_with("/owner.reds"));
    }

    #[test]
    fn generate_fix_skips_non_community_sources() {
        let owner_source = "module Other\nclass Hidden {}\n";
        let caller_source = "import Other.Hidden\nfunc Use() {}\n";
        let sources = ast::SourceMap::new();
        sources.push_back("owner.script", owner_source);
        sources.push_back("caller.script", caller_source);
        let interner = TypeInterner::default();
        let mut reporter = DiagnosticReporter::default();
        let (unit, symbols) = analyze(&sources, &interner, &mut reporter);
        let diagnostics = reporter.into_reported();
        let (sender, _receiver) = crossbeam_channel::unbounded();
        let ctx = LspContext::new(sender);
        for diag in diagnostics {
            let file = sources.get(diag.span().file).unwrap();
            assert!(
                generate_fix(&diag, file, Some(&unit), &symbols, &sources, &ctx).is_none(),
                "{diag:?}"
            );
        }
    }

    #[test]
    fn private_import_code_edit_handles_import_forms() {
        let owner_source = "module Mod\nclass A {}\npublic class B {}\n";
        let cases = [
            ("import Mod.*\nfunc Use() {}\n", "A", Some("Mod.A")),
            ("import Mod.{A, B}\nfunc Use() {}\n", "A", Some("Mod.A")),
            ("import Mod.A\nfunc Use() {}\n", "A", Some("Mod.A")),
            ("import Mod.*\nfunc Use() {}\n", "B", Some("Mod.B")),
            ("import Mod.*\nfunc Use() {}\n", "Missing", None),
            ("import Mod.A as Alias\nfunc Use() {}\n", "A", None),
        ];
        for (source, name, expected) in cases {
            let caller_source = source.to_owned();
            let sources = ast::SourceMap::new();
            sources.push_back("owner.reds", owner_source);
            let caller = sources.push_back("caller.reds", &caller_source);
            let interner = TypeInterner::default();
            let mut reporter = DiagnosticReporter::default();
            let (_unit, symbols) = analyze(&sources, &interner, &mut reporter);
            let import_end = caller_source.find('\n').unwrap() as u32;
            let diag = Diagnostic::ImportIsPrivate(name, Span::new(0, import_end, caller));
            let file = sources.get(caller).unwrap();
            let edit = private_import_code_edit(&diag, file, &symbols);
            match expected {
                Some(qualified) => {
                    let Some(CodeEdit::MakeTypePublic(type_id)) = edit else {
                        panic!("expected MakeTypePublic for {source:?}, got {edit:?}");
                    };
                    assert_eq!(type_id.as_str(), qualified);
                }
                None => assert!(edit.is_none(), "unexpected edit for {source:?}: {edit:?}"),
            }
        }
    }
}
