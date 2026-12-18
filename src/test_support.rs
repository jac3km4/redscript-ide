use crossbeam_channel::Receiver;
use lsp_server::Message;
use lsp_types as lsp;
use lsp_types::notification::Notification;

use crate::server::LspContext;

/// A context and receiver pair for tests that inspect emitted notifications.
pub(crate) fn test_context() -> (LspContext, Receiver<Message>) {
    let (sender, receiver) = crossbeam_channel::unbounded();
    (LspContext::new(sender), receiver)
}

/// Creates a temporary directory under the canonical temp path.
///
/// Windows runners can expose `TEMP` through an 8.3 alias such as `RUNNER~1`,
/// so tests resolve it first to keep path comparisons stable.
pub(crate) fn canonical_tempdir() -> tempfile::TempDir {
    tempfile::tempdir_in(std::fs::canonicalize(std::env::temp_dir()).unwrap()).unwrap()
}

/// Drains all queued notifications of one LSP type from `receiver`.
pub(crate) fn drain_notifications<N: Notification>(receiver: &Receiver<Message>) -> Vec<N::Params>
where
    N::Params: serde::de::DeserializeOwned,
{
    receiver
        .try_iter()
        .filter_map(|message| {
            let Message::Notification(notification) = message else {
                return None;
            };
            if notification.method != N::METHOD {
                return None;
            }
            Some(
                serde_json::from_value(notification.params)
                    .unwrap_or_else(|error| panic!("invalid {} params: {error}", N::METHOD)),
            )
        })
        .collect()
}

pub(crate) fn drain_diagnostics(
    receiver: &Receiver<Message>,
) -> Vec<lsp::PublishDiagnosticsParams> {
    drain_notifications::<lsp::notification::PublishDiagnostics>(receiver)
}

pub(crate) fn drain_diagnostics_for_uri(
    receiver: &Receiver<Message>,
    uri: &lsp::Uri,
) -> Vec<lsp::PublishDiagnosticsParams> {
    drain_diagnostics(receiver)
        .into_iter()
        .filter(|publication| &publication.uri == uri)
        .collect()
}

pub(crate) fn drain_logs(receiver: &Receiver<Message>) -> Vec<lsp::LogMessageParams> {
    drain_notifications::<lsp::notification::LogMessage>(receiver)
}

pub(crate) fn drain_show_messages(receiver: &Receiver<Message>) -> Vec<lsp::ShowMessageParams> {
    drain_notifications::<lsp::notification::ShowMessage>(receiver)
}
