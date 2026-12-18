use std::fmt::Display;
use std::path::{Path, PathBuf};

use crossbeam_channel::Sender;
use lsp_server::Message;
use lsp_types as lsp;

use super::uri::uri_from_path;
use crate::buffers::Buffer;

/// Preserve the client's preference order, with plaintext as the capability default.
fn preferred_markup(formats: Option<&[lsp::MarkupKind]>) -> lsp::MarkupKind {
    formats
        .into_iter()
        .flatten()
        .find(|kind| matches!(kind, lsp::MarkupKind::Markdown | lsp::MarkupKind::PlainText))
        .cloned()
        .unwrap_or(lsp::MarkupKind::PlainText)
}

fn plaintext_marked_string(value: &lsp::MarkedString) -> String {
    match value {
        lsp::MarkedString::String(value) => plaintext_markup(value),
        lsp::MarkedString::LanguageString(value) => value.value.clone(),
    }
}

/// Remove the Markdown structure emitted by our displays, keeping fenced code literal.
/// This is not a general Markdown parser for arbitrary user documentation.
fn plaintext_markup(markdown: &str) -> String {
    let mut lines = Vec::new();
    let mut fenced = false;
    for line in markdown.lines() {
        let trimmed = line.trim();
        if let Some(rest) = trimmed.strip_prefix("```") {
            if fenced {
                fenced = false;
            } else if let Some(code) = rest.strip_suffix("```") {
                // Field displays use a single-line fence rather than a code block.
                lines.push(code.to_owned());
            } else {
                fenced = true;
            }
        } else if fenced {
            lines.push(line.to_owned());
        } else if matches!(trimmed, "---" | "***" | "___") {
            lines.push(String::new());
        } else {
            let heading = trimmed.trim_start_matches('#');
            let text = if heading.len() != trimmed.len() && heading.starts_with(' ') {
                heading.trim_start()
            } else {
                line
            };
            lines.push(text.replace('`', ""));
        }
    }
    lines.join("\n").trim().to_owned()
}

/// The client capabilities that shape a completion response's presentation.
///
/// Fixed after `initialize`, so a server can cache the response it adapted for
/// these flags and reuse it across prefix edits.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct CompletionPresentation {
    pub(crate) snippets: bool,
    pub(crate) label_details: bool,
    pub(crate) documentation: lsp::MarkupKind,
}

#[derive(Debug, Clone)]
pub struct LspContext {
    sender: Sender<Message>,
    diagnostic_tags: Vec<lsp::DiagnosticTag>,
    code_action_literals: bool,
    code_action_data: bool,
    code_action_resolve_edit: bool,
    code_action_disabled: bool,
    workspace_edit_document_changes: bool,
    completion_snippets: bool,
    completion_label_details: bool,
    completion_documentation_format: lsp::MarkupKind,
    /// Whether the client resolves completion documentation lazily, so the
    /// server may omit it from the initial response.
    completion_resolve_documentation: bool,
    hover_format: lsp::MarkupKind,
    hierarchical_document_symbols: bool,
}

impl LspContext {
    pub(crate) fn new(sender: Sender<Message>) -> Self {
        Self {
            sender,
            diagnostic_tags: vec![],
            code_action_literals: false,
            code_action_data: false,
            code_action_resolve_edit: false,
            code_action_disabled: false,
            workspace_edit_document_changes: false,
            completion_snippets: false,
            completion_label_details: false,
            completion_documentation_format: lsp::MarkupKind::PlainText,
            completion_resolve_documentation: false,
            hover_format: lsp::MarkupKind::PlainText,
            hierarchical_document_symbols: false,
        }
    }

    pub(crate) fn set_diagnostic_capabilities(&mut self, capabilities: &lsp::ClientCapabilities) {
        self.diagnostic_tags = capabilities
            .text_document
            .as_ref()
            .and_then(|doc| doc.publish_diagnostics.as_ref())
            .and_then(|diags| diags.tag_support.as_ref())
            .map(|support| support.value_set.clone())
            .unwrap_or_default();
    }

    pub(crate) fn set_code_action_capabilities(&mut self, capabilities: &lsp::ClientCapabilities) {
        let support = capabilities
            .text_document
            .as_ref()
            .and_then(|doc| doc.code_action.as_ref());
        self.code_action_literals =
            support.is_some_and(|s| s.code_action_literal_support.is_some());
        self.code_action_data = support.and_then(|s| s.data_support).unwrap_or(false);
        self.code_action_resolve_edit = support
            .and_then(|s| s.resolve_support.as_ref())
            .is_some_and(|s| s.properties.iter().any(|property| property == "edit"));
        self.code_action_disabled = support.and_then(|s| s.disabled_support).unwrap_or(false);
        self.workspace_edit_document_changes = capabilities
            .workspace
            .as_ref()
            .and_then(|workspace| workspace.workspace_edit.as_ref())
            .and_then(|edit| edit.document_changes)
            .unwrap_or(false);
    }

    pub(crate) fn set_presentation_capabilities(&mut self, capabilities: &lsp::ClientCapabilities) {
        let doc = capabilities.text_document.as_ref();
        self.hierarchical_document_symbols = doc
            .and_then(|doc| doc.document_symbol.as_ref())
            .and_then(|symbols| symbols.hierarchical_document_symbol_support)
            .unwrap_or(false);
        let completion = doc
            .and_then(|doc| doc.completion.as_ref())
            .and_then(|completion| completion.completion_item.as_ref());
        self.completion_snippets = completion
            .and_then(|item| item.snippet_support)
            .unwrap_or(false);
        self.completion_label_details = completion
            .and_then(|item| item.label_details_support)
            .unwrap_or(false);
        self.completion_documentation_format =
            preferred_markup(completion.and_then(|item| item.documentation_format.as_deref()));
        self.completion_resolve_documentation = completion
            .and_then(|item| item.resolve_support.as_ref())
            .is_some_and(|support| support.properties.iter().any(|p| p == "documentation"));
        self.hover_format = preferred_markup(
            doc.and_then(|doc| doc.hover.as_ref())
                .and_then(|hover| hover.content_format.as_deref()),
        );
    }

    pub(crate) fn adapt_document_symbols(
        &self,
        symbols: lsp::DocumentSymbolResponse,
        uri: &lsp::Uri,
    ) -> lsp::DocumentSymbolResponse {
        fn flatten(
            symbols: Vec<lsp::DocumentSymbol>,
            uri: &lsp::Uri,
            container_name: Option<&str>,
            result: &mut Vec<lsp::SymbolInformation>,
        ) {
            for symbol in symbols {
                #[allow(deprecated)]
                result.push(lsp::SymbolInformation {
                    name: symbol.name.clone(),
                    kind: symbol.kind,
                    tags: symbol.tags,
                    deprecated: symbol.deprecated,
                    location: lsp::Location::new(uri.clone(), symbol.range),
                    container_name: container_name.map(str::to_owned),
                });
                flatten(
                    symbol.children.unwrap_or_default(),
                    uri,
                    Some(&symbol.name),
                    result,
                );
            }
        }

        match symbols {
            lsp::DocumentSymbolResponse::Nested(symbols) if !self.hierarchical_document_symbols => {
                let mut result = Vec::new();
                flatten(symbols, uri, None, &mut result);
                lsp::DocumentSymbolResponse::Flat(result)
            }
            symbols => symbols,
        }
    }

    pub(crate) fn adapt_hover(&self, hover: &mut lsp::Hover) {
        if self.hover_format == lsp::MarkupKind::PlainText {
            let value = match &hover.contents {
                lsp::HoverContents::Markup(content) => {
                    if content.kind == lsp::MarkupKind::PlainText {
                        return;
                    }
                    plaintext_markup(&content.value)
                }
                lsp::HoverContents::Scalar(value) => plaintext_marked_string(value),
                lsp::HoverContents::Array(values) => values
                    .iter()
                    .map(plaintext_marked_string)
                    .collect::<Vec<_>>()
                    .join("\n\n"),
            };
            hover.contents = lsp::HoverContents::Markup(lsp::MarkupContent {
                kind: lsp::MarkupKind::PlainText,
                value,
            });
        }
    }

    pub(crate) fn completion_presentation(&self) -> CompletionPresentation {
        CompletionPresentation {
            snippets: self.completion_snippets,
            label_details: self.completion_label_details,
            documentation: self.completion_documentation_format.clone(),
        }
    }

    pub(crate) fn adapt_completion(&self, completion: &mut lsp::CompletionResponse) {
        let items = match completion {
            lsp::CompletionResponse::Array(items) => items,
            lsp::CompletionResponse::List(list) => &mut list.items,
        };
        for item in items {
            self.adapt_completion_item(item);
        }
    }

    /// Adapts one item of a completion response to the negotiated presentation.
    fn adapt_completion_item(&self, item: &mut lsp::CompletionItem) {
        if !self.completion_snippets
            && item.insert_text_format == Some(lsp::InsertTextFormat::SNIPPET)
        {
            item.insert_text = Some(item.label.clone());
            item.insert_text_format = Some(lsp::InsertTextFormat::PLAIN_TEXT);
        }
        if !self.completion_label_details {
            item.label_details = None;
        }
        self.adapt_completion_documentation(item);
    }

    /// Converts an item's Markdown documentation to plaintext when the client
    /// does not accept Markdown.
    pub(crate) fn adapt_completion_documentation(&self, item: &mut lsp::CompletionItem) {
        if self.completion_documentation_format == lsp::MarkupKind::PlainText
            && let Some(lsp::Documentation::MarkupContent(content)) = &mut item.documentation
            && content.kind == lsp::MarkupKind::Markdown
        {
            content.value = plaintext_markup(&content.value);
            content.kind = lsp::MarkupKind::PlainText;
        }
    }

    pub fn supports_lazy_completion_documentation(&self) -> bool {
        self.completion_resolve_documentation
    }

    pub fn supports_code_action_resolve_edit(&self) -> bool {
        self.code_action_literals && self.code_action_data && self.code_action_resolve_edit
    }

    pub fn supports_code_action_disabled(&self) -> bool {
        self.code_action_disabled
    }

    pub fn supports_workspace_edit_document_changes(&self) -> bool {
        self.workspace_edit_document_changes
    }

    pub fn supports_diagnostic_tag(&self, tag: &lsp::DiagnosticTag) -> bool {
        self.diagnostic_tags.contains(tag)
    }

    pub fn logger(&self) -> LspLog<'_> {
        LspLog::new(self)
    }

    pub fn show_message(&self, typ: lsp::MessageType, message: impl Display) {
        self.notify::<lsp::notification::ShowMessage>(lsp::ShowMessageParams {
            typ,
            message: message.to_string(),
        });
    }

    pub fn notify<N: lsp::notification::Notification>(&self, params: N::Params) {
        let notification = lsp_server::Notification::new(N::METHOD.into(), params);
        self.sender.send(Message::Notification(notification)).ok();
    }

    pub fn uri(&self, path: &Path) -> anyhow::Result<lsp::Uri> {
        uri_from_path(path)
    }
}

#[derive(Debug)]
pub struct LspLog<'a> {
    context: &'a LspContext,
}

impl<'a> LspLog<'a> {
    fn new(context: &'a LspContext) -> Self {
        Self { context }
    }

    /// Emits a high-volume diagnostic log only when verbose logging is enabled.
    ///
    /// The message closure is not called otherwise, so default builds pay no
    /// string allocation or JSON-RPC notification for these per-edit,
    /// per-request, and per-query logs. Tests always enable them so their log
    /// assertions keep working.
    #[cfg(any(test, feature = "verbose-logs"))]
    pub fn verbose(&self, message: impl FnOnce() -> String) {
        self.context
            .notify::<lsp::notification::LogMessage>(lsp::LogMessageParams {
                typ: lsp::MessageType::INFO,
                message: message(),
            });
    }

    #[cfg(not(any(test, feature = "verbose-logs")))]
    pub fn verbose(&self, _message: impl FnOnce() -> String) {}

    pub fn info(&self, message: impl Display) {
        self.context
            .notify::<lsp::notification::LogMessage>(lsp::LogMessageParams {
                typ: lsp::MessageType::INFO,
                message: message.to_string(),
            });
    }

    pub fn warn(&self, message: impl Display) {
        self.context
            .notify::<lsp::notification::LogMessage>(lsp::LogMessageParams {
                typ: lsp::MessageType::WARNING,
                message: message.to_string(),
            });
    }

    pub fn error(&self, message: impl Display) {
        self.context
            .notify::<lsp::notification::LogMessage>(lsp::LogMessageParams {
                typ: lsp::MessageType::ERROR,
                message: message.to_string(),
            });
    }
}

#[derive(Debug, Clone)]
pub struct Document<'a> {
    path: PathBuf,
    buffer: &'a Buffer,
}

impl<'a> Document<'a> {
    pub(crate) fn new(path: PathBuf, buffer: &'a Buffer) -> Self {
        Self { path, buffer }
    }

    pub fn path(&self) -> &Path {
        &self.path
    }

    pub fn buffer(&self) -> &Buffer {
        self.buffer
    }
}

#[derive(Debug, Clone)]
pub struct CodeLocation<'a> {
    document: Document<'a>,
    pos: u32,
}

impl<'a> CodeLocation<'a> {
    pub(crate) fn new(document: Document<'a>, pos: u32) -> Self {
        Self { document, pos }
    }

    pub fn doc(&self) -> &Document<'a> {
        &self.document
    }

    pub fn pos(&self) -> u32 {
        self.pos
    }

    pub fn with_pos(self, pos: u32) -> Self {
        Self {
            document: self.document,
            pos,
        }
    }
}
#[cfg(test)]
mod tests {
    use serde_json::json;

    use super::*;
    use crate::server::presentation_capabilities;

    #[test]
    fn presentation_capabilities_default_to_plaintext_without_optional_features() {
        let (sender, _receiver) = crossbeam_channel::unbounded();
        let mut ctx = LspContext::new(sender);
        for capabilities in [
            lsp::ClientCapabilities::default(),
            serde_json::from_value(
                json!({"textDocument": {"completion": {"completionItem": {}}, "hover": {}}}),
            )
            .unwrap(),
            presentation_capabilities(json!([]), false),
        ] {
            ctx.set_presentation_capabilities(&capabilities);
            assert!(!ctx.completion_snippets);
            assert!(!ctx.completion_label_details);
            assert_eq!(
                ctx.completion_documentation_format,
                lsp::MarkupKind::PlainText
            );
            assert_eq!(ctx.hover_format, lsp::MarkupKind::PlainText);
        }
    }

    #[test]
    fn presentation_capabilities_respect_format_preference_and_reset() {
        let (sender, _receiver) = crossbeam_channel::unbounded();
        let mut ctx = LspContext::new(sender);
        for (formats, expected) in [
            (json!(["markdown", "plaintext"]), lsp::MarkupKind::Markdown),
            (json!(["plaintext", "markdown"]), lsp::MarkupKind::PlainText),
            (json!(["markdown"]), lsp::MarkupKind::Markdown),
        ] {
            ctx.set_presentation_capabilities(&presentation_capabilities(formats, true));
            assert!(ctx.completion_snippets);
            assert!(ctx.completion_label_details);
            assert_eq!(ctx.completion_documentation_format, expected);
            assert_eq!(ctx.hover_format, expected);
        }
        ctx.set_presentation_capabilities(&lsp::ClientCapabilities::default());
        assert!(!ctx.completion_snippets);
        assert!(!ctx.completion_label_details);
        assert_eq!(
            ctx.completion_documentation_format,
            lsp::MarkupKind::PlainText
        );
        assert_eq!(ctx.hover_format, lsp::MarkupKind::PlainText);
    }

    #[test]
    fn completion_features_and_formats_are_negotiated_independently() {
        let (sender, _receiver) = crossbeam_channel::unbounded();
        let mut ctx = LspContext::new(sender);
        ctx.set_presentation_capabilities(
            &serde_json::from_value(json!({
                "textDocument": {
                    "completion": {"completionItem": {
                        "snippetSupport": true,
                        "documentationFormat": ["plaintext", "markdown"]
                    }},
                    "hover": {"contentFormat": ["markdown", "plaintext"]}
                }
            }))
            .unwrap(),
        );
        let mut completion = serde_json::from_value(json!([{
            "label": "Foo", "labelDetails": {"detail": "()"},
            "insertText": "Foo()", "insertTextFormat": 2,
            "documentation": {"kind": "markdown", "value": "---\nDocs."}
        }]))
        .unwrap();
        ctx.adapt_completion(&mut completion);
        let result = serde_json::to_value(completion).unwrap();
        assert_eq!(result[0]["insertText"], "Foo()");
        assert_eq!(result[0]["insertTextFormat"], 2);
        assert!(result[0].get("labelDetails").is_none());
        assert_eq!(
            result[0]["documentation"],
            json!({"kind": "plaintext", "value": "Docs."})
        );
        assert_eq!(ctx.hover_format, lsp::MarkupKind::Markdown);

        ctx.set_presentation_capabilities(
            &serde_json::from_value(json!({
                "textDocument": {"completion": {"completionItem": {"labelDetailsSupport": true}}}
            }))
            .unwrap(),
        );
        let mut completion = serde_json::from_value(json!([{
            "label": "Foo", "labelDetails": {"detail": "()"},
            "insertText": "Foo(${1:value})", "insertTextFormat": 2
        }]))
        .unwrap();
        ctx.adapt_completion(&mut completion);
        let result = serde_json::to_value(completion).unwrap();
        assert_eq!(result[0]["labelDetails"], json!({"detail": "()"}));
        assert_eq!(result[0]["insertText"], "Foo");
        assert_eq!(result[0]["insertTextFormat"], 1);
    }

    #[test]
    fn plaintext_removes_generated_markdown_but_preserves_code() {
        assert_eq!(
            plaintext_markup(
                "### Signature\n```\nFoo(value: Int32) -> Bool\n```\n---\nDocs with `code`.\n---\n### Symbol\n```\nFoo\n```\n"
            ),
            "Signature\nFoo(value: Int32) -> Bool\n\nDocs with code.\n\nSymbol\nFoo"
        );
        assert_eq!(
            plaintext_markup("### Field\n```value: Int32```\n---\nThe stored value.\n\n"),
            "Field\nvalue: Int32\n\nThe stored value."
        );
        assert_eq!(
            plaintext_markup("### Type\n```\nInt32\n```\n"),
            "Type\nInt32"
        );
        assert_eq!(
            plaintext_markup("```reds\n### literal\n---\n`value`\n```"),
            "### literal\n---\n`value`"
        );
        let docs = crate::display::DocDisplay::new(&["/// Example `value`."]).to_string();
        assert_eq!(plaintext_markup(&docs), "Example value.");
    }

    #[test]
    fn plaintext_hover_handles_legacy_contents_and_leaves_plaintext_literal() {
        let (sender, _receiver) = crossbeam_channel::unbounded();
        let ctx = LspContext::new(sender);
        for (contents, expected) in [
            (json!("### Type\n```\nInt32\n```"), "Type\nInt32"),
            (
                json!(["### Type", {"language": "reds", "value": "`literal`"}]),
                "Type\n\n`literal`",
            ),
            (
                json!({"kind": "plaintext", "value": "### literal"}),
                "### literal",
            ),
        ] {
            let mut hover = serde_json::from_value(json!({"contents": contents})).unwrap();
            ctx.adapt_hover(&mut hover);
            assert_eq!(
                serde_json::to_value(hover).unwrap()["contents"],
                json!({"kind": "plaintext", "value": expected})
            );
        }
    }

    #[test]
    fn code_action_lazy_edits_require_all_client_capabilities() {
        let (sender, _receiver) = crossbeam_channel::unbounded();
        let mut ctx = LspContext::new(sender);
        assert!(!ctx.supports_code_action_resolve_edit());
        for literals in [false, true] {
            for data in [false, true] {
                for edit in [false, true] {
                    let mut support = json!({"dataSupport": data, "resolveSupport": {"properties": if edit { vec!["edit"] } else { vec!["command"] }}});
                    if literals {
                        support["codeActionLiteralSupport"] =
                            json!({"codeActionKind": {"valueSet": ["quickfix"]}});
                    }
                    ctx.set_code_action_capabilities(
                        &serde_json::from_value(json!({"textDocument": {"codeAction": support}}))
                            .unwrap(),
                    );
                    assert_eq!(
                        ctx.supports_code_action_resolve_edit(),
                        literals && data && edit
                    );
                }
            }
        }
        ctx.set_code_action_capabilities(&lsp::ClientCapabilities::default());
        assert!(!ctx.supports_code_action_resolve_edit());
    }
}
