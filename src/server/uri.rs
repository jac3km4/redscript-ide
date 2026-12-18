use std::path::{Path, PathBuf};
use std::str::FromStr;

use anyhow::bail;
use lsp_types as lsp;

use super::context::LspContext;

pub(crate) fn is_file_uri(uri: &lsp::Uri) -> bool {
    uri.scheme()
        .is_some_and(|scheme| scheme.eq_lowercase("file"))
}

pub(crate) fn path_from_uri(uri: &lsp::Uri) -> anyhow::Result<PathBuf> {
    if !is_file_uri(uri) {
        bail!("Unsupported URI scheme");
    }

    let stripped = uri.path().as_estr().decode().into_string()?;
    #[cfg(windows)]
    let path = PathBuf::from(stripped.trim_start_matches('/'));
    #[cfg(not(windows))]
    let path = {
        let bytes = stripped.as_bytes();
        if bytes.len() >= 3
            && bytes[0] == b'/'
            && bytes[1].is_ascii_alphabetic()
            && bytes[2] == b':'
        {
            PathBuf::from(&stripped[1..])
        } else {
            PathBuf::from(&*stripped)
        }
    };
    Ok(path)
}

/// Resolves workspace folder URIs to paths, skipping folders that do not use the
/// `file` scheme. Clients may advertise virtual or untitled folders, which have
/// no filesystem path; ignoring them keeps initialization from aborting.
pub(crate) fn workspace_folder_paths(
    folders: impl IntoIterator<Item = lsp::WorkspaceFolder>,
    context: &LspContext,
) -> anyhow::Result<Vec<PathBuf>> {
    folders
        .into_iter()
        .filter(|folder| {
            let is_file = is_file_uri(&folder.uri);
            if !is_file {
                context.logger().verbose(|| {
                    format!(
                        "Ignoring workspace folder with unsupported URI scheme uri={}",
                        folder.uri.as_str(),
                    )
                });
            }
            is_file
        })
        .map(|folder| path_from_uri(&folder.uri))
        .collect()
}

pub(crate) fn uri_from_path(path: &Path) -> anyhow::Result<lsp::Uri> {
    let mut encoded_path = fluent_uri::encoding::EString::new();
    let path_str = path.to_string_lossy().replace('\\', "/");
    // canonicalize() uses Windows extended-length paths; these are not URI paths.
    let path_str = path_str.strip_prefix("//?/").unwrap_or(&path_str);

    if !path_str.starts_with('/') {
        encoded_path.encode::<fluent_uri::encoding::encoder::Path>(&b"/");
    }
    encoded_path.encode::<fluent_uri::encoding::encoder::Path>(&path_str);

    let uri = fluent_uri::Uri::builder()
        .scheme(fluent_uri::component::Scheme::new_or_panic("file"))
        .authority(fluent_uri::component::Authority::EMPTY)
        .path(&encoded_path)
        .build()?;
    Ok(lsp::Uri::from_str(uri.as_str())?)
}

#[cfg(test)]
mod tests {
    use std::str::FromStr;

    use super::*;

    #[test]
    fn test_uri_from_windows_path() {
        let path = PathBuf::from("C:/some/path/r6");
        let uri = uri_from_path(&path).unwrap();
        assert_eq!(uri.to_string(), "file:///C:/some/path/r6");
    }

    #[test]
    fn test_uri_from_windows_path_with_backslashes() {
        let path = PathBuf::from("C:\\some\\path\\r6");
        let uri = uri_from_path(&path).unwrap();
        assert_eq!(uri.to_string(), "file:///C:/some/path/r6");
    }

    #[test]
    #[cfg(not(windows))]
    fn test_uri_from_unix_path() {
        let path = PathBuf::from("/some/path/r6");
        let uri = uri_from_path(&path).unwrap();
        assert_eq!(uri.to_string(), "file:///some/path/r6");
    }

    #[test]
    fn test_path_from_windows_uri() {
        let uri = lsp::Uri::from_str("file:///C:/some/path/r6").unwrap();
        let path = path_from_uri(&uri).unwrap();
        assert_eq!(path, PathBuf::from("C:/some/path/r6"));
    }

    #[test]
    #[cfg(not(windows))]
    fn test_path_from_unix_uri() {
        let uri = lsp::Uri::from_str("file:///some/path/r6").unwrap();
        let path = path_from_uri(&uri).unwrap();
        assert_eq!(path, PathBuf::from("/some/path/r6"));
    }

    #[test]
    fn workspace_folder_paths_skip_non_file_schemes() {
        let (sender, _receiver) = crossbeam_channel::unbounded();
        let context = LspContext::new(sender);
        let folders = vec![
            lsp::WorkspaceFolder {
                uri: "file:///C:/workspace".parse().unwrap(),
                name: "workspace".into(),
            },
            lsp::WorkspaceFolder {
                uri: "untitled:Untitled-1".parse().unwrap(),
                name: "untitled".into(),
            },
            lsp::WorkspaceFolder {
                uri: "file:///C:/other".parse().unwrap(),
                name: "other".into(),
            },
        ];
        assert_eq!(
            workspace_folder_paths(folders, &context).unwrap(),
            [PathBuf::from("C:/workspace"), PathBuf::from("C:/other")]
        );
    }
}
