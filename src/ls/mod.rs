use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::ops::Range;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};

use anyhow::Context;
use hashbrown::{HashMap, HashSet};
use lsp_types as lsp;
use redscript_community_formatter::{FormatSettings, format_document};
use redscript_compiler_api::ast::Span;
use redscript_compiler_api::{
    Diagnostic, LoweredCompilationUnit, QueryTarget, Symbols, TypeId, TypeSchema, ast,
};

use crate::analysis::{AnalysisMode, AnalysisSnapshot, BaseEnv, CacheBytes};
use crate::code_actions::{Fix, FixMap, FixRequest, FixScope, generate_fix};
use crate::completions::{
    CompletionResolveData, generate_completions, member_completion_range,
    repair_completion_terminator,
};
use crate::diagnostics::{DiagnosticBatch, DiagnosticTracker, diagnostic_tags};
use crate::dialect::{self, Dialect};
use crate::positions::{span_location, span_range};
use crate::query::ExprAt;
use crate::server::{CodeLocation, CompletionPresentation, Document, LanguageServer, LspContext};
use crate::workspace::{
    FileResolution, LoadedWorkspace, Overlay, WorkspaceConfig, collect_workspace_sources,
    content_hash, record_source_read_error,
};

mod document_symbols;

const EMBEDDED_CACHE: &[u8] = include_bytes!("../../assets/api.redscripts.zlib");
const REDMOD_SUBSET_DOCS_URL: &str =
    "https://github.com/jac3km4/redscript/blob/1800a8d/crates/compiler/redmod/adapter/README.md";
/// Disabled-action reason shared by stale single fixes and fix-all actions.
const STALE_FIX_REASON: &str =
    "This fix is stale because workspace files changed; save to refresh diagnostics";

/// Fails fast when the analysis worker's current request was cancelled.
///
/// Query entry points call this so a `$/cancelRequest` that arrives before the
/// expensive analysis phase aborts the work instead of computing a result the
/// worker would discard anyway.
pub(crate) fn cancelled() -> anyhow::Result<()> {
    if crate::server::is_cancelled() {
        anyhow::bail!("request cancelled");
    }
    Ok(())
}

/// Accumulates compiler diagnostics and refreshed quick fixes across the
/// workspace and standalone analyses performed during one publish pass.
struct CompilerDiagnostics {
    by_file: BTreeMap<PathBuf, Vec<lsp::Diagnostic>>,
    fixes: FixMap,
}

pub struct RedscriptLanguageServer {
    /// Loaded configuration for each LSP workspace folder, keyed by folder path.
    workspace_folders: HashMap<PathBuf, WorkspaceConfig>,
    config_warnings: BTreeSet<String>,
    reported_config_warnings: BTreeSet<String>,
    io_warnings: BTreeSet<String>,
    reported_io_warnings: BTreeSet<String>,
    /// Warnings contributed by standalone read failures; replaced whenever
    /// standalone analyses are rebuilt so recovered files drop their warnings.
    standalone_io_warnings: BTreeSet<String>,
    /// Standalone paths that are analyzed, including ones whose last read failed.
    tracked_standalone_paths: HashSet<PathBuf>,
    /// Snapshot of the whole workspace, rebuilt on discovery or overlay changes.
    workspace_snapshot: AnalysisSnapshot,
    cached_fixes: FixMap,
    overlays: HashMap<PathBuf, Overlay>,
    /// One snapshot per file analyzed outside every workspace root.
    standalone_snapshots: HashMap<PathBuf, AnalysisSnapshot>,
    generation: u64,
    missing_roots: BTreeSet<PathBuf>,
    reported_missing_roots: BTreeSet<PathBuf>,
    warned_extensions: HashSet<PathBuf>,
    diagnostics: DiagnosticTracker,
    completion_cache: Mutex<Option<CachedCompletion>>,
    /// Monotonic id of the completion response currently cached, so a stale
    /// `completionItem/resolve` is rejected instead of returning a wrong doc.
    completion_generation: AtomicU64,
    /// Test-only count of workspace snapshot rebuilds, used to assert that a
    /// standalone edit leaves the workspace snapshot alone.
    #[cfg(test)]
    workspace_rebuilds: usize,
}

struct CachedCompletion {
    path: PathBuf,
    /// Byte offset of the `.` member-access token the response was computed for.
    dot_offset: usize,
    source_without_member: String,
    other_overlays: BTreeMap<PathBuf, Arc<str>>,
    raw_response: Arc<lsp::CompletionResponse>,
    /// Documentation deferred out of `raw_response` when the client resolves it
    /// lazily, indexed by each item's `data.id`.
    docs: Vec<String>,
    /// Identifies this cached response's `docs` so a resolve against a newer
    /// response is not answered with the wrong documentation. `None` when the
    /// response did not defer documentation.
    generation: Option<u64>,
    /// The response adapted to a client's completion presentation capabilities,
    /// produced on first use. Capabilities are fixed after `initialize`, so this
    /// normally holds one entry that every later request reuses.
    adapted_response: Option<(CompletionPresentation, Arc<lsp::CompletionResponse>)>,
}

/// Case-insensitive substring match used by `workspace/symbol` queries.
fn contains_ignore_ascii_case(haystack: &str, needle: &str) -> bool {
    if needle.is_empty() {
        return true;
    }
    if needle.is_ascii() {
        haystack
            .as_bytes()
            .windows(needle.len())
            .any(|window| window.eq_ignore_ascii_case(needle.as_bytes()))
    } else {
        haystack.to_lowercase().contains(&needle.to_lowercase())
    }
}

/// Orders a file's edits by position so `TextEdit` ordering is deterministic.
/// The LSP applies edits in array order, and diagnostic-span iteration order
/// (hash-map backed) is otherwise unspecified.
fn sort_text_edits(edits: &mut [lsp::TextEdit]) {
    edits.sort_by(|a, b| {
        (
            a.range.start.line,
            a.range.start.character,
            a.range.end.line,
            a.range.end.character,
            a.new_text.as_str(),
        )
            .cmp(&(
                b.range.start.line,
                b.range.start.character,
                b.range.end.line,
                b.range.end.character,
                b.new_text.as_str(),
            ))
    });
}

/// Whether `cached` matches the current overlays excluding `path`, without
/// allocating a comparison map on cache hits.
fn overlays_match(
    cached: &BTreeMap<PathBuf, Arc<str>>,
    overlays: &HashMap<PathBuf, Overlay>,
    path: &Path,
) -> bool {
    let expected = overlays.len() - usize::from(overlays.contains_key(path));
    expected == cached.len()
        && overlays.iter().all(|(other, overlay)| {
            other == path || cached.get(other).is_some_and(|text| text == &overlay.text)
        })
}

/// Whether a standalone `AnalysisSnapshot` was built from exactly `text` at
/// `path`, so its already-forced analysis can be reused as-is.
fn standalone_matches(cache: &AnalysisSnapshot, path: &Path, text: &str) -> bool {
    cache.borrow_file_ids().get(path).is_some_and(|&id| {
        cache.with_sources(|sources| sources.get(id).is_some_and(|file| file.source() == text))
    })
}

impl RedscriptLanguageServer {
    pub fn new(
        cache_path: &Path,
        workspace_folders: impl IntoIterator<Item = impl Into<PathBuf>>,
    ) -> anyhow::Result<Self> {
        let cache_bytes = fs::read(cache_path)?;
        // A user-supplied cache must be validated so `main` can fall back to the
        // embedded cache when it is corrupt.
        Self::from_bytes(cache_bytes.into(), workspace_folders, true)
    }

    pub fn embedded(
        workspace_folders: impl IntoIterator<Item = impl Into<PathBuf>>,
    ) -> anyhow::Result<Self> {
        let cache_bytes = miniz_oxide::inflate::decompress_to_vec_zlib(EMBEDDED_CACHE)
            .map_err(|err| anyhow::anyhow!("failed to decompress embedded cache: {err:?}"))?;
        // The compiled-in cache is trusted and its zlib stream is already
        // checksummed, so skip the redundant eager decode.
        Self::from_bytes(cache_bytes.into(), workspace_folders, false)
    }

    fn from_bytes(
        cache_bytes: CacheBytes,
        workspace_folders: impl IntoIterator<Item = impl Into<PathBuf>>,
        validate: bool,
    ) -> anyhow::Result<Self> {
        let mut loaded_folders = HashMap::new();
        let mut config_diagnostics = BTreeMap::new();
        let mut config_warnings = BTreeSet::new();
        for dir in workspace_folders {
            let dir: PathBuf = dir.into();
            let dir = dialect::identity(&dir);
            let loaded = WorkspaceConfig::load(&dir, None);
            if let Some(diagnostic) = loaded.diagnostic {
                config_diagnostics.insert(loaded.dotfile_path, diagnostic);
            }
            config_warnings.extend(loaded.warnings);
            loaded_folders.insert(dir, loaded.workspace);
        }
        let source_roots = loaded_folders.iter().flat_map(|(_, w)| w.roots.clone());
        let mut missing_roots = BTreeSet::new();
        let mut read_diagnostics = BTreeMap::new();
        let mut io_warnings = BTreeSet::new();
        let sources = collect_workspace_sources(
            source_roots,
            &HashMap::new(),
            |_| false,
            &mut missing_roots,
            &mut read_diagnostics,
            &mut io_warnings,
        );
        let mut diagnostics = DiagnosticTracker::default();
        diagnostics.set_read_diagnostics(read_diagnostics);
        diagnostics.set_config_diagnostics(config_diagnostics);
        let base = Arc::new(BaseEnv::new(cache_bytes));
        // Validate a configured cache once, so a corrupt file is reported at
        // startup (and `main` can fall back to the embedded cache) instead of on
        // the first analysis. The trusted embedded cache skips this decode, and
        // a validated cache warms the shared base for the first snapshot.
        if validate {
            base.ensure_decoded()?;
        }
        Ok(Self {
            workspace_snapshot: AnalysisSnapshot::from_sources(base, sources)?,
            workspace_folders: loaded_folders,
            config_warnings,
            reported_config_warnings: BTreeSet::new(),
            io_warnings,
            reported_io_warnings: BTreeSet::new(),
            standalone_io_warnings: BTreeSet::new(),
            tracked_standalone_paths: HashSet::new(),
            cached_fixes: HashMap::new(),
            overlays: HashMap::new(),
            standalone_snapshots: HashMap::new(),
            generation: 0,
            missing_roots,
            reported_missing_roots: BTreeSet::new(),
            warned_extensions: HashSet::new(),
            diagnostics,
            completion_cache: Mutex::new(None),
            completion_generation: AtomicU64::new(1),
            #[cfg(test)]
            workspace_rebuilds: 0,
        })
    }

    fn invalidate(&mut self) {
        self.generation = self.generation.wrapping_add(1);
        // Cached fixes are validated per file against the current source
        // contents, so an unrelated edit must not discard fixes for untouched
        // files. `collect_compiler_diagnostics` refreshes each analyzed file's
        // fixes on every save.
    }

    fn build_edit_snapshot(&self) -> anyhow::Result<AnalysisSnapshot> {
        let sources = ast::SourceMap::new();
        let mut files: BTreeMap<PathBuf, String> = BTreeMap::new();
        self.workspace_snapshot.with_sources(|active| {
            for (_, file) in active.files() {
                if self
                    .workspace_snapshot
                    .borrow_file_ids()
                    .contains_key(file.path())
                {
                    let text = self.overlays.get(file.path()).map_or_else(
                        || file.source().to_owned(),
                        |overlay| overlay.text.to_string(),
                    );
                    files.insert(file.path().to_owned(), text);
                }
            }
        });
        for (path, overlay) in &self.overlays {
            if self.resolve_file(path).as_workspace().is_some() {
                files.insert(path.clone(), overlay.text.to_string());
            }
        }
        for (path, text) in files {
            sources.push_back(path, text);
        }
        AnalysisSnapshot::from_sources(self.workspace_snapshot.borrow_base().clone(), sources)
    }

    fn build_workspace_snapshot(
        &self,
        roots: impl IntoIterator<Item = PathBuf>,
        missing_roots: &mut BTreeSet<PathBuf>,
        read_diagnostics: &mut BTreeMap<PathBuf, lsp::Diagnostic>,
        io_warnings: &mut BTreeSet<String>,
    ) -> anyhow::Result<AnalysisSnapshot> {
        let sources = collect_workspace_sources(
            roots,
            &self.overlays,
            |path| self.resolve_file(path).as_workspace().is_some(),
            missing_roots,
            read_diagnostics,
            io_warnings,
        );
        AnalysisSnapshot::from_sources(self.workspace_snapshot.borrow_base().clone(), sources)
    }

    fn rebuild(&mut self, ctx: &LspContext) -> anyhow::Result<()> {
        self.rebuild_scoped(ctx, true, true, true)
    }

    /// Whether `path` belongs to a loaded workspace, and so dirties the
    /// workspace snapshot rather than a standalone analysis.
    fn is_workspace_document(&self, path: &Path) -> bool {
        self.resolve_file(path).as_workspace().is_some()
    }

    /// Rebuilds the workspace and/or standalone snapshots, logging progress.
    ///
    /// `workspace`/`standalone` select which partition is recomputed; a document
    /// edit only dirties one of them. A `reload` always dirties both, because it
    /// re-reads the workspace from disk and can move files between partitions.
    fn rebuild_scoped(
        &mut self,
        ctx: &LspContext,
        reload: bool,
        workspace: bool,
        standalone: bool,
    ) -> anyhow::Result<()> {
        let workspace = workspace || reload;
        let standalone = standalone || reload;
        let started = std::time::Instant::now();
        ctx.logger().verbose(|| {
            format!(
                "Rebuild started reload={reload} workspace={workspace} standalone={standalone} overlays={} versions={:?}",
                self.overlays.len(),
                self.overlays
                    .iter()
                    .map(|(path, overlay)| (path, overlay.version))
                    .collect::<Vec<_>>(),
            )
        });
        let result = self.rebuild_inner(ctx, reload, workspace, standalone);
        match &result {
            Ok(()) => ctx.logger().verbose(|| {
                format!(
                    "Rebuild finished generation={} elapsed_ms={:.3}",
                    self.generation,
                    started.elapsed().as_secs_f64() * 1000.0,
                )
            }),
            Err(error) => ctx.logger().error(format!(
                "Rebuild failed generation={} elapsed_ms={:.3}: {error:#}",
                self.generation,
                started.elapsed().as_secs_f64() * 1000.0,
            )),
        }
        result
    }

    fn rebuild_inner(
        &mut self,
        ctx: &LspContext,
        reload: bool,
        workspace_dirty: bool,
        standalone_dirty: bool,
    ) -> anyhow::Result<()> {
        let started = std::time::Instant::now();
        self.invalidate();

        // Read diagnostics are partitioned so only the dirty partition is
        // recomputed; the other keeps its entries.
        let (mut workspace_reads, mut standalone_reads): (
            BTreeMap<PathBuf, lsp::Diagnostic>,
            BTreeMap<PathBuf, lsp::Diagnostic>,
        ) = self
            .diagnostics
            .read_diagnostics()
            .iter()
            .map(|(path, diag)| (path.clone(), diag.clone()))
            .partition(|(path, _)| self.resolve_file(path).as_workspace().is_some());
        let mut io_warnings = self.io_warnings.clone();
        let mut missing_roots = BTreeSet::new();

        if workspace_dirty {
            #[cfg(test)]
            {
                self.workspace_rebuilds += 1;
            }
            if reload {
                self.completion_cache().take();
                workspace_reads.clear();
                // Keep standalone warnings; their partition is rebuilt
                // independently below when it is dirty.
                io_warnings.retain(|warning| self.standalone_io_warnings.contains(warning));
            }
            ctx.logger().verbose(|| {
                if reload {
                    "Rebuild phase=workspace discovery, parsing and analysis".to_owned()
                } else {
                    "Rebuild phase=cached sources, overlays and analysis (no workspace scan)"
                        .to_owned()
                }
            });
            let workspace = if reload {
                self.build_workspace_snapshot(
                    self.workspace_folders
                        .values()
                        .flat_map(|workspace| workspace.roots.clone()),
                    &mut missing_roots,
                    &mut workspace_reads,
                    &mut io_warnings,
                )?
            } else {
                self.build_edit_snapshot()?
            };
            self.workspace_snapshot = workspace;
            ctx.logger().verbose(|| {
                format!(
                    "Rebuild workspace ready elapsed_ms={:.3}",
                    started.elapsed().as_secs_f64() * 1000.0,
                )
            });
        }

        if standalone_dirty {
            ctx.logger()
                .verbose(|| "Rebuild phase=standalone analysis".to_owned());
            let paths: HashSet<_> = self
                .standalone_snapshots
                .keys()
                .chain(self.tracked_standalone_paths.iter())
                .chain(self.overlays.keys())
                .filter(|path| self.resolve_file(path).as_workspace().is_none())
                .cloned()
                .collect();
            // Take the previous caches so an unchanged standalone file keeps its
            // already-analyzed snapshot instead of re-interning the base-game
            // symbols into a fresh snapshot.
            let mut reusable = std::mem::take(&mut self.standalone_snapshots);
            let mut standalone = HashMap::with_capacity(paths.len());
            let mut active_standalone_paths = HashSet::new();
            for warning in &self.standalone_io_warnings {
                io_warnings.remove(warning);
            }
            let mut standalone_io_warnings = BTreeSet::new();
            for path in paths {
                let text = self
                    .overlays
                    .get(&path)
                    .map(|overlay| Ok(overlay.text.clone()))
                    .unwrap_or_else(|| fs::read_to_string(&path).map(Arc::from));
                match text {
                    Ok(text) => {
                        active_standalone_paths.insert(path.clone());
                        // A successful read supersedes any prior read error.
                        standalone_reads.remove(&path);
                        if let Some(cache) = reusable.remove(&path)
                            && standalone_matches(&cache, &path, &text)
                        {
                            standalone.insert(path, cache);
                            continue;
                        }
                        let sources = ast::SourceMap::new();
                        sources.push_back(&path, text.to_string());
                        standalone.insert(
                            path,
                            AnalysisSnapshot::from_sources(
                                self.workspace_snapshot.borrow_base().clone(),
                                sources,
                            )?,
                        );
                    }
                    Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
                    Err(error) => {
                        active_standalone_paths.insert(path.clone());
                        record_source_read_error(
                            &path,
                            &error,
                            &mut standalone_reads,
                            &mut standalone_io_warnings,
                        );
                    }
                }
            }
            io_warnings.extend(standalone_io_warnings.iter().cloned());
            self.standalone_io_warnings = standalone_io_warnings;
            // Drop read errors for paths that are no longer active.
            standalone_reads.retain(|path, _| active_standalone_paths.contains(path));
            self.standalone_snapshots = standalone;
            self.tracked_standalone_paths = active_standalone_paths;
        }

        if reload {
            self.missing_roots = missing_roots;
        }
        workspace_reads.extend(standalone_reads);
        self.diagnostics.set_read_diagnostics(workspace_reads);
        self.io_warnings = io_warnings;
        if reload {
            self.report_workspace_warnings(ctx);
        } else {
            self.log_io_warnings(ctx);
        }
        Ok(())
    }

    /// Collects and publishes diagnostics synchronously. Kept for unit tests;
    /// production code publishes through the protocol thread instead.
    #[cfg(test)]
    pub fn publish_all_diagnostics(&mut self, ctx: &LspContext) -> anyhow::Result<()> {
        if let Some(batch) = self.collect_diagnostic_batch(ctx, || false)? {
            self.diagnostics.apply_and_flush(batch, ctx)?;
        }
        Ok(())
    }

    /// Computes every diagnostic the server would publish without mutating the
    /// client-visible publication state.
    ///
    /// `should_abort` is consulted between expensive phases so a superseded
    /// computation can stop early and return `Ok(None)`; in that case the
    /// quick-fix cache is still refreshed for whatever was analyzed, but no
    /// batch is produced and nothing is published.
    pub(crate) fn collect_diagnostic_batch(
        &mut self,
        ctx: &LspContext,
        should_abort: impl Fn() -> bool,
    ) -> anyhow::Result<Option<DiagnosticBatch>> {
        let abort = || should_abort() || crate::server::is_cancelled();
        if abort() {
            return Ok(None);
        }
        let mut collected = CompilerDiagnostics {
            by_file: BTreeMap::new(),
            fixes: std::mem::take(&mut self.cached_fixes),
        };
        self.with_workspace_analysis(|unit, symbols, diagnostics, sources| {
            self.collect_compiler_diagnostics(
                Some(unit),
                diagnostics,
                symbols,
                sources,
                &mut collected,
                ctx,
            )
        })?;
        if abort() {
            self.cached_fixes = collected.fixes;
            return Ok(None);
        }
        for cache in self.standalone_snapshots.values() {
            cache.with_lowered(|unit, symbols, diagnostics, sources| {
                self.collect_compiler_diagnostics(
                    Some(unit),
                    diagnostics,
                    symbols,
                    sources,
                    &mut collected,
                    ctx,
                )
            })?;
            if abort() {
                self.cached_fixes = collected.fixes;
                return Ok(None);
            }
        }
        self.cached_fixes = collected.fixes;
        self.prune_cached_fixes();
        let versions = self
            .overlays
            .iter()
            .map(|(path, overlay)| (path.clone(), overlay.version))
            .collect();
        Ok(Some(self.diagnostics.snapshot(collected.by_file, versions)))
    }

    /// Drops cached quick fixes for files that are no longer part of any
    /// analyzed snapshot, so removing a workspace folder or deleting a file
    /// does not leave its fixes addressable.
    fn prune_cached_fixes(&mut self) {
        let workspace = self.workspace_snapshot.borrow_file_ids();
        let standalone = &self.standalone_snapshots;
        let overlays = &self.overlays;
        self.cached_fixes.retain(|path, _| {
            workspace.contains_key(path)
                || standalone.contains_key(path)
                || overlays.contains_key(path)
        });
    }

    /// The most specific source root containing `path`, together with the
    /// workspace folder that owns it and its loaded configuration.
    fn find_source_root(&self, path: &Path) -> Option<(&PathBuf, &PathBuf, &WorkspaceConfig)> {
        self.workspace_folders
            .iter()
            .flat_map(|(owner, workspace)| {
                workspace
                    .roots
                    .iter()
                    .map(move |root| (root, owner, workspace))
            })
            .filter(|(root, _, _)| path.starts_with(root))
            .max_by(|(a, owner_a, _), (b, owner_b, _)| {
                a.components()
                    .count()
                    .cmp(&b.components().count())
                    .then_with(|| owner_b.cmp(owner_a))
            })
    }

    fn resolve_file(&self, path: &Path) -> FileResolution<'_> {
        let path = dialect::identity(path);
        if let Some((root, _, workspace)) = self.find_source_root(&path) {
            // An open buffer that the workspace walk would skip is treated as
            // if it had never been discovered, so it cannot be injected into
            // workspace compilation.
            if dialect::is_ignored(&path, root) {
                FileResolution::NonWorkspace
            } else {
                FileResolution::Workspace(workspace)
            }
        } else {
            FileResolution::NonWorkspace
        }
    }

    /// Returns the workspace folder key (the key of `self.workspace_folders`) that owns
    /// `path`, or `None` when the path is not part of any workspace.
    fn workspace_folder_for(&self, path: &Path) -> Option<PathBuf> {
        let path = dialect::identity(path);
        let (root, owner, _) = self.find_source_root(&path)?;
        (!dialect::is_ignored(&path, root)).then(|| owner.clone())
    }

    fn hover_at(
        &self,
        loc: CodeLocation<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<Option<lsp::Hover>> {
        cancelled()?;
        if Dialect::of(loc.doc().path()).is_none() {
            return Ok(None);
        }
        let requested_pos = loc.pos();
        self.expr_at(
            loc,
            |at| {
                let range = at.expr().and_then(|e| {
                    let span = e.span();
                    span_range(span, at.sources().get(span.file)?)
                });
                let span = at.expr().map(redscript_compiler_api::ir::Expr::span);
                let value = at.display().to_string();
                ctx.logger().verbose(|| {
                    format!(
                        "Hover payload content_bytes={} range={range:?} expression_span={span:?} contains_requested_byte={:?}",
                        value.len(),
                        span.map(|span| span.contains(requested_pos)),
                    )
                });
                if value.is_empty() {
                    return Ok(None);
                }
                Ok(Some(lsp::Hover {
                    contents: lsp::HoverContents::Markup(lsp::MarkupContent {
                        kind: lsp::MarkupKind::Markdown,
                        value,
                    }),
                    range,
                }))
            },
            ctx,
        )
    }

    fn completion_cache(&self) -> std::sync::MutexGuard<'_, Option<CachedCompletion>> {
        self.completion_cache
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    fn completion_at(
        &self,
        loc: CodeLocation<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<Arc<lsp::CompletionResponse>> {
        cancelled()?;
        if Dialect::of(loc.doc().path()).is_none() {
            return Ok(Arc::new(lsp::CompletionResponse::Array(vec![])));
        }
        let contents = loc.doc().buffer().contents().to_string();
        let Some(member) = member_completion_range(&contents, loc.pos()) else {
            ctx.logger().verbose(|| {
                format!(
                    "Completion empty path={} byte_offset={}: cursor is not after a member-access dot (only member completion is supported)",
                    loc.doc().path().display(),
                    loc.pos(),
                )
            });
            return Ok(Arc::new(lsp::CompletionResponse::Array(vec![])));
        };
        ctx.logger().verbose(|| {
            format!(
                "Completion receiver path={} byte_offset={} erased_member_range={member:?}",
                loc.doc().path().display(),
                loc.pos(),
            )
        });
        let path = dialect::identity(loc.doc().path());
        let dot_offset = member.start;
        if let Some(cached) = {
            let cache = self.completion_cache();
            if let Some(cached) = cache.as_ref()
                && cached.path == path
                && cached.dot_offset == dot_offset
                && cached.source_without_member.len() == contents.len() - member.len()
                && cached
                    .source_without_member
                    .starts_with(&contents[..dot_offset])
                && cached
                    .source_without_member
                    .ends_with(&contents[member.end..])
                && overlays_match(&cached.other_overlays, &self.overlays, &path)
            {
                Some(cached.raw_response.clone())
            } else {
                None
            }
        } {
            ctx.logger()
                .verbose(|| "Completion analysis=reused member results".to_owned());
            return Ok(cached);
        }
        // Only allocate the stripped source and overlay snapshot on a miss.
        let source_without_member = {
            let mut stripped = contents.clone();
            stripped.replace_range(member.clone(), "");
            stripped
        };
        let other_overlays: BTreeMap<_, _> = self
            .overlays
            .iter()
            .filter(|(other, _)| **other != path)
            .map(|(path, overlay)| (path.clone(), overlay.text.clone()))
            .collect();
        let dialect = Dialect::of(loc.doc().path());
        // A client that can resolve documentation lazily gets it omitted from
        // the response and looked up again from the cache on
        // `completionItem/resolve`.
        let resolve_generation = ctx
            .supports_lazy_completion_documentation()
            .then(|| self.completion_generation.fetch_add(1, Ordering::Relaxed));
        let generated = self.expr_at_with(
            loc.with_pos(member.start as u32),
            Some(member),
            Some(contents),
            |at| generate_completions(at, dialect, resolve_generation),
            ctx,
        )?;
        let response = Arc::new(lsp::CompletionResponse::Array(generated.items));
        *self.completion_cache() = Some(CachedCompletion {
            path,
            dot_offset,
            source_without_member,
            other_overlays,
            raw_response: response.clone(),
            docs: generated.docs,
            generation: resolve_generation,
            adapted_response: None,
        });
        Ok(response)
    }

    /// Returns the completion response adapted to the client's presentation
    /// capabilities, reusing the adapted form across prefix edits at the same
    /// receiver. The raw response stays cached so the trait's [`completion`]
    /// remains independent of client capabilities.
    ///
    /// [`completion`]: LanguageServer::completion
    fn completion_for_client(
        &self,
        loc: CodeLocation<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<Arc<lsp::CompletionResponse>> {
        let response = self.completion_at(loc, ctx)?;
        let presentation = ctx.completion_presentation();
        let mut cache = self.completion_cache();
        if let Some(cached) = cache.as_mut()
            && Arc::ptr_eq(&cached.raw_response, &response)
            && let Some((key, adapted)) = &cached.adapted_response
            && *key == presentation
        {
            return Ok(adapted.clone());
        }
        let mut adapted = response.as_ref().clone();
        ctx.adapt_completion(&mut adapted);
        let adapted = Arc::new(adapted);
        if let Some(cached) = cache.as_mut()
            && Arc::ptr_eq(&cached.raw_response, &response)
        {
            cached.adapted_response = Some((presentation, adapted.clone()));
        }
        Ok(adapted)
    }

    /// Populates the documentation deferred out of a completion item.
    ///
    /// The item's `data` carries the generation of the response it came from and
    /// an index into that response's deferred docs. A resolve against a
    /// superseded generation (the cache moved on) leaves the item untouched
    /// rather than returning the wrong documentation. Payloads this server did
    /// not attach are preserved so a client or proxy relying on them keeps them.
    fn completion_resolve(
        &self,
        mut item: lsp::CompletionItem,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::CompletionItem> {
        let Some(data) = item.data.as_ref() else {
            return Ok(item);
        };
        let Ok(resolve) = <CompletionResolveData as serde::Deserialize>::deserialize(data) else {
            return Ok(item);
        };
        item.data = None;
        let cache = self.completion_cache();
        let Some(cached) = cache.as_ref() else {
            return Ok(item);
        };
        if cached.generation != Some(resolve.generation) {
            return Ok(item);
        }
        let Some(doc) = cached.docs.get(resolve.id) else {
            return Ok(item);
        };
        item.documentation = Some(lsp::Documentation::MarkupContent(lsp::MarkupContent {
            kind: lsp::MarkupKind::Markdown,
            value: doc.clone(),
        }));
        ctx.adapt_completion_documentation(&mut item);
        Ok(item)
    }

    fn definition_at(
        &self,
        loc: CodeLocation<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::GotoDefinitionResponse> {
        cancelled()?;
        if Dialect::of(loc.doc().path()).is_none() {
            return Ok(lsp::GotoDefinitionResponse::Array(vec![]));
        }
        self.expr_at(
            loc,
            |at| {
                let locations = at
                    .definition_span()
                    .and_then(|span| Some(vec![span_location(span, at.sources(), ctx)?]))
                    .unwrap_or_default();
                Ok(locations.into())
            },
            ctx,
        )
    }

    fn workspace_symbols(
        &self,
        query: &str,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::WorkspaceSymbolResponse> {
        cancelled()?;
        self.with_workspace_analysis(|_, syms, _, sources| {
            let funcs = syms.free_functions().filter_map(|e| {
                let name = e.name().to_string();
                let span = e.func().span()?;
                if !contains_ignore_ascii_case(&name, query) {
                    return None;
                }
                #[allow(deprecated)]
                Some(lsp::SymbolInformation {
                    name,
                    kind: lsp::SymbolKind::FUNCTION,
                    tags: None,
                    deprecated: None,
                    location: span_location(span, sources, ctx)?,
                    container_name: None,
                })
            });
            let mut results = Vec::new();
            for (id, def) in syms.types() {
                cancelled()?;
                let kind = match def.schema() {
                    TypeSchema::Aggregate(agg) if agg.flags().is_struct() => {
                        lsp::SymbolKind::STRUCT
                    }
                    TypeSchema::Aggregate(_) => lsp::SymbolKind::CLASS,
                    TypeSchema::Enum(_) => lsp::SymbolKind::ENUM,
                    TypeSchema::Primitive => continue,
                };
                let mut push =
                    |name: &str, kind, span: Option<Span>, container: Option<TypeId<'_>>| {
                        if contains_ignore_ascii_case(name, query)
                            && let Some(location) =
                                span.and_then(|span| span_location(span, sources, ctx))
                        {
                            #[allow(deprecated)]
                            results.push(lsp::SymbolInformation {
                                name: name.to_owned(),
                                kind,
                                tags: None,
                                deprecated: None,
                                location,
                                container_name: container.map(|id| id.to_string()),
                            });
                        }
                    };
                push(&id.as_str(), kind, def.span(), None);
                if let TypeSchema::Aggregate(agg) = def.schema() {
                    for method in agg.methods().iter() {
                        push(
                            method.name(),
                            lsp::SymbolKind::METHOD,
                            method.func().span(),
                            Some(id),
                        );
                    }
                    for field in agg.fields().iter() {
                        push(
                            field.name(),
                            lsp::SymbolKind::FIELD,
                            field.field().span(),
                            Some(id),
                        );
                    }
                }
            }
            results.extend(funcs);
            Ok(lsp::WorkspaceSymbolResponse::Flat(results))
        })
    }

    pub(crate) fn document_symbols(
        &self,
        doc: Document<'_>,
        _ctx: &LspContext,
    ) -> anyhow::Result<lsp::DocumentSymbolResponse> {
        cancelled()?;
        Ok(lsp::DocumentSymbolResponse::Nested(
            document_symbols::document_symbols(doc.path(), doc.buffer().contents().to_string()),
        ))
    }

    fn format_document(
        &self,
        doc: Document<'_>,
        tab_size: u16,
        ctx: &LspContext,
    ) -> anyhow::Result<Vec<lsp::TextEdit>> {
        cancelled()?;
        let Some(dialect) = Dialect::of(doc.path()) else {
            return Ok(vec![]);
        };
        let resolved = self.resolve_file(doc.path());
        let mut settings = resolved
            .as_workspace()
            .map(|ws| ws.format_settings.clone())
            .unwrap_or(FormatSettings::DEFAULT);
        // Fall back to the indentation the client negotiated when `.redscript`
        // does not explicitly configure `format.indent`.
        if resolved
            .as_workspace()
            .is_none_or(|ws| ws.format_indent.is_none())
        {
            settings.indent = tab_size.max(1);
        }

        let contents = doc.buffer().contents();
        let map = ast::SourceMap::new();
        let id = map.push_back(doc.path(), contents.to_string());
        let file = map.get(id).context("missing source file")?;

        let formatted = match dialect {
            Dialect::Redmod => match redscript_redmod_formatter::format_source(file.source(), id) {
                Ok(formatted) => Some(formatted),
                Err(errors) => {
                    if let Some(first) = errors.first() {
                        ctx.logger().verbose(|| {
                            format!(
                                "Formatting skipped path={}: syntax error ({first})",
                                doc.path().display(),
                            )
                        });
                    }
                    None
                }
            },
            Dialect::Community => {
                let (module, errors) = format_document(file.source(), id, &settings);
                if let Some(first) = errors.first() {
                    ctx.logger().verbose(|| {
                        format!(
                            "Formatting skipped path={}: syntax error ({first})",
                            doc.path().display(),
                        )
                    });
                    None
                } else {
                    module.map(|module| module.to_string())
                }
            }
        };
        if let Some(formatted) = formatted
            && formatted != file.source()
        {
            let end_offset =
                u32::try_from(file.source().len()).context("document exceeds 4 GiB")?;
            let end = crate::positions::file_position(file, end_offset)
                .context("invalid document end")?;
            let edit =
                lsp::TextEdit::new(lsp::Range::new(lsp::Position::new(0, 0), end), formatted);
            return Ok(vec![edit]);
        };

        Ok(vec![])
    }

    fn code_action(
        &self,
        path: PathBuf,
        span: Range<u32>,
        context: lsp::CodeActionContext,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::CodeActionResponse> {
        cancelled()?;
        if Dialect::of(&path) != Some(Dialect::Community)
            || context.only.as_ref().is_some_and(|kinds| {
                !kinds
                    .iter()
                    .any(|kind| kind.as_str().is_empty() || kind == &lsp::CodeActionKind::QUICKFIX)
            })
        {
            return Ok(vec![]);
        }
        let path = dialect::identity(&path);
        let scope = match self.workspace_folder_for(&path) {
            Some(ws_root) => FixScope::Workspace(ws_root),
            None => FixScope::Standalone(path.clone()),
        };
        let fixes = &self.cached_fixes;

        let mut actions = Vec::new();
        let mut fix_all_kinds = Vec::new();
        let mut fix_hashes = HashMap::new();
        for (&(start, end), slot_fixes) in
            fixes.get(&path).into_iter().flat_map(|fixes| fixes.iter())
        {
            let matches = if span.is_empty() {
                start == span.start || (start < span.start && span.start < end)
            } else if start == end {
                span.contains(&start)
            } else {
                start < span.end && span.start < end
            };
            if !matches {
                continue;
            }
            for fix in slot_fixes {
                if !self.is_valid_fix_cached(fix, &mut fix_hashes) {
                    continue;
                }
                let matched_diagnostics = fix.matching_diagnostics(&context.diagnostics);
                let fix_one = lsp::CodeAction {
                    title: fix.title(),
                    kind: Some(lsp::CodeActionKind::QUICKFIX),
                    diagnostics: (!matched_diagnostics.is_empty()).then_some(matched_diagnostics),
                    data: Some(serde_json::to_value(FixRequest::FixOne(Box::new(
                        fix.clone(),
                    )))?),
                    is_preferred: Some(true),
                    ..Default::default()
                };

                actions.push(fix_one);
                if fix_all_kinds.contains(&fix.kind) {
                    continue;
                }
                fix_all_kinds.push(fix.kind);
                let fix_all_title = match &scope {
                    FixScope::Workspace(_) => {
                        format!("{} - fix all in the workspace", fix.kind)
                    }
                    FixScope::Standalone(_) => format!("{} - fix all in this file", fix.kind),
                };
                let fix_all = lsp::CodeAction {
                    title: fix_all_title,
                    kind: Some(lsp::CodeActionKind::QUICKFIX),
                    data: Some(serde_json::to_value(FixRequest::FixAll(
                        fix.kind,
                        scope.clone(),
                    ))?),
                    ..Default::default()
                };

                actions.push(fix_all);
            }
        }
        actions
            .into_iter()
            .map(|action| {
                let action = if ctx.supports_code_action_resolve_edit() {
                    action
                } else {
                    self.code_action_resolve(action, ctx)?
                };
                Ok(lsp::CodeActionOrCommand::CodeAction(action))
            })
            .collect()
    }

    /// Populates the deferred edit of a code action. Payloads this server did
    /// not attach are preserved untouched, and a resolved action's own payload
    /// is cleared.
    fn code_action_resolve(
        &self,
        mut action: lsp::CodeAction,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::CodeAction> {
        cancelled()?;
        let Some(data) = action.data.as_ref() else {
            return Ok(action);
        };

        let Ok(request) = <FixRequest as serde::Deserialize>::deserialize(data) else {
            return Ok(action);
        };
        action.data = None;
        match request {
            FixRequest::FixOne(fix) if self.is_valid_fix(&fix) => {
                action.edit = Some(self.workspace_edit(vec![(fix.uri, vec![fix.edit])], ctx));
            }
            FixRequest::FixAll(kind, scope) => {
                let mut unique = HashSet::<(lsp::Uri, lsp::Range)>::new();

                #[allow(clippy::mutable_key_type)]
                let mut edits = std::collections::HashMap::<lsp::Uri, Vec<lsp::TextEdit>>::new();
                let fixes = &self.cached_fixes;
                let mut selected = Vec::new();
                match &scope {
                    FixScope::Standalone(target) => {
                        if let Some(slots) = fixes.get(target) {
                            selected.extend(slots.values().flatten());
                        }
                    }
                    FixScope::Workspace(ws_root) => {
                        for (path, slots) in fixes {
                            if self.workspace_folder_for(path).as_ref() == Some(ws_root) {
                                selected.extend(slots.values().flatten());
                            }
                        }
                    }
                }
                let mut file_hashes = HashMap::new();
                for fix in selected
                    .into_iter()
                    .filter(|f| f.kind == kind)
                    .filter(|f| self.is_valid_fix_cached(f, &mut file_hashes))
                {
                    if unique.insert((fix.uri.clone(), fix.edit.range)) {
                        edits
                            .entry(fix.uri.clone())
                            .or_default()
                            .push(fix.edit.clone());
                    }
                }

                if edits.is_empty() {
                    self.disable_action(&mut action, STALE_FIX_REASON, ctx);
                } else {
                    action.edit = Some(self.workspace_edit(edits.into_iter().collect(), ctx));
                }
            }
            other => {
                let reason = match other {
                    FixRequest::FixOne(fix)
                        if crate::server::path_from_uri(&fix.uri)
                            .is_ok_and(|path| Dialect::of(&path) != Some(Dialect::Community)) =>
                    {
                        "Quick fixes are only supported for community REDscript (.reds) files"
                    }
                    _ => STALE_FIX_REASON,
                };
                self.disable_action(&mut action, reason, ctx);
            }
        }
        Ok(action)
    }

    /// Marks an action whose edits are no longer applicable, using the
    /// disabled-action capability the client negotiated when supported.
    fn disable_action(&self, action: &mut lsp::CodeAction, reason: &'static str, ctx: &LspContext) {
        action.edit = None;
        if ctx.supports_code_action_disabled() {
            action.disabled = Some(lsp::CodeActionDisabled {
                reason: reason.into(),
            });
        }
    }

    fn workspace_edit(
        &self,
        edits: Vec<(lsp::Uri, Vec<lsp::TextEdit>)>,
        ctx: &LspContext,
    ) -> lsp::WorkspaceEdit {
        let mut edits = edits;
        edits.sort_by(|(a, _), (b, _)| a.as_str().cmp(b.as_str()));
        for (_, file_edits) in &mut edits {
            sort_text_edits(file_edits);
        }
        if ctx.supports_workspace_edit_document_changes() {
            lsp::WorkspaceEdit {
                document_changes: Some(lsp::DocumentChanges::Edits(
                    edits
                        .into_iter()
                        .map(|(uri, edits)| {
                            let version = crate::server::path_from_uri(&uri)
                                .ok()
                                .and_then(|path| self.overlays.get(&dialect::identity(&path)))
                                .map(|overlay| overlay.version);
                            lsp::TextDocumentEdit {
                                text_document: lsp::OptionalVersionedTextDocumentIdentifier {
                                    uri,
                                    version,
                                },
                                edits: edits.into_iter().map(lsp::OneOf::Left).collect(),
                            }
                        })
                        .collect(),
                )),
                ..Default::default()
            }
        } else {
            #[allow(clippy::mutable_key_type)]
            let changes = edits.into_iter().collect();
            lsp::WorkspaceEdit {
                changes: Some(changes),
                ..Default::default()
            }
        }
    }

    fn is_valid_fix(&self, fix: &Fix) -> bool {
        let mut hashes = HashMap::new();
        self.is_valid_fix_cached(fix, &mut hashes)
    }

    /// Like [`Self::is_valid_fix`], but memoizes the on-disk content hash per path so a
    /// fix-all over many fixes in the same unchanged file reads it once.
    fn is_valid_fix_cached(&self, fix: &Fix, hashes: &mut HashMap<PathBuf, Option<u64>>) -> bool {
        let Ok(path) = crate::server::path_from_uri(&fix.uri) else {
            return false;
        };
        if Dialect::of(&path) != Some(Dialect::Community) {
            return false;
        }
        let path = dialect::identity(&path);
        if let Some(overlay) = self.overlays.get(&path) {
            return content_hash(overlay.text.as_bytes()) == fix.expected_source_hash;
        }
        let hash = *hashes
            .entry(path.clone())
            .or_insert_with(|| fs::read(&path).ok().map(|bytes| content_hash(&bytes)));
        hash == Some(fix.expected_source_hash)
    }

    pub fn report_workspace_warnings(&mut self, ctx: &LspContext) {
        let configured: HashSet<_> = self
            .workspace_folders
            .values()
            .flat_map(|workspace| workspace.roots.iter())
            .collect();
        for root in self.reported_missing_roots.difference(&self.missing_roots) {
            if configured.contains(root) {
                ctx.logger().info(format!(
                    "Source root '{}' is available again.",
                    root.display()
                ));
            }
        }
        drop(configured);
        for root in self.missing_roots.difference(&self.reported_missing_roots) {
            let message = format!(
                "Source root '{}' is missing; treating it as temporarily empty. Restore/create the directory or update source_roots in .redscript, then refresh the workspace.",
                root.display()
            );
            ctx.logger().warn(&message);
            ctx.show_message(lsp::MessageType::WARNING, message);
        }
        self.reported_missing_roots.clone_from(&self.missing_roots);
        self.log_config_warnings(ctx);
        self.log_io_warnings(ctx);
    }

    fn log_io_warnings(&mut self, ctx: &LspContext) {
        for warning in self.io_warnings.difference(&self.reported_io_warnings) {
            ctx.logger().warn(warning);
            ctx.show_message(lsp::MessageType::WARNING, warning);
        }
        self.reported_io_warnings.clone_from(&self.io_warnings);
    }

    fn log_config_warnings(&mut self, ctx: &LspContext) {
        for warning in self
            .config_warnings
            .difference(&self.reported_config_warnings)
        {
            ctx.logger().warn(warning);
            ctx.show_message(lsp::MessageType::WARNING, warning);
        }
        self.reported_config_warnings
            .clone_from(&self.config_warnings);
    }

    fn reload_workspaces(&mut self) {
        self.reload_workspaces_with(&HashMap::new());
    }

    /// Reloads workspace configuration for every loaded folder, reusing the
    /// results in `preloaded` for folders the caller has already loaded.
    fn reload_workspaces_with(&mut self, preloaded: &HashMap<PathBuf, LoadedWorkspace>) {
        dialect::clear_path_caches();
        let mut workspace_folders = HashMap::with_capacity(self.workspace_folders.len());
        let mut config_diagnostics = BTreeMap::new();
        let mut config_warnings = BTreeSet::new();
        for (dir, previous) in &self.workspace_folders {
            let loaded = match preloaded.get(dir) {
                Some(loaded) => loaded.clone(),
                None => WorkspaceConfig::load(dir, Some(previous)),
            };
            if let Some(diagnostic) = loaded.diagnostic {
                config_diagnostics.insert(loaded.dotfile_path, diagnostic);
            }
            config_warnings.extend(loaded.warnings);
            workspace_folders.insert(dir.clone(), loaded.workspace);
        }
        self.workspace_folders = workspace_folders;
        self.diagnostics.set_config_diagnostics(config_diagnostics);
        self.config_warnings = config_warnings;
    }

    fn with_workspace_analysis<A>(
        &self,
        mut cb: impl for<'ctx> FnMut(
            &LoweredCompilationUnit<'ctx>,
            &Symbols<'ctx>,
            &[&Diagnostic<'ctx>],
            &'ctx ast::SourceMap,
        ) -> anyhow::Result<A>,
    ) -> anyhow::Result<A> {
        self.workspace_snapshot.with_lowered(&mut cb)
    }

    #[cfg(test)]
    fn publish_diagnostics<'ctx>(
        &mut self,
        diags: &[&Diagnostic<'ctx>],
        symbols: &Symbols<'ctx>,
        sources: &'ctx ast::SourceMap,
        ctx: &LspContext,
    ) -> anyhow::Result<()> {
        let mut batch = CompilerDiagnostics {
            by_file: BTreeMap::new(),
            fixes: std::mem::take(&mut self.cached_fixes),
        };
        self.collect_compiler_diagnostics(None, diags, symbols, sources, &mut batch, ctx)?;
        self.cached_fixes = batch.fixes;
        self.diagnostics.set_compiler(batch.by_file);
        let overlays = &self.overlays;
        self.diagnostics.flush(ctx, |path| {
            overlays.get(path).map(|overlay| overlay.version)
        })
    }

    /// Converts the compiler diagnostics produced for `sources` into LSP
    /// diagnostics, refreshing the quick-fix cache for every analyzed file,
    /// and accumulates them into `batch` for a later `flush`.
    fn collect_compiler_diagnostics<'ctx>(
        &self,
        unit: Option<&LoweredCompilationUnit<'ctx>>,
        diags: &[&Diagnostic<'ctx>],
        symbols: &Symbols<'ctx>,
        sources: &'ctx ast::SourceMap,
        batch: &mut CompilerDiagnostics,
        ctx: &LspContext,
    ) -> anyhow::Result<()> {
        let mut file_diags = HashMap::new();
        for diag in diags {
            let file = diag.span().file;
            if sources
                .get(file)
                .is_some_and(|f| Dialect::of(f.path()).is_some())
            {
                file_diags.entry(file).or_insert_with(Vec::new).push(diag);
            }
        }

        for (_, file) in sources.files() {
            batch.fixes.remove(file.path());
        }

        for (file, diags) in file_diags {
            let file = sources.get(file).context("missing source file")?;
            let path = file.path();

            let slots = batch.fixes.entry_ref(path).or_default();
            for diag in &diags {
                if Dialect::of(path) == Some(Dialect::Community)
                    && let Some(fix) = generate_fix(diag, file, unit, symbols, sources, ctx)
                {
                    let span = diag.span();
                    slots.entry((span.start, span.end)).or_default().push(fix);
                }
            }

            let mut diags: Vec<_> = diags
                .into_iter()
                .map(|diag| (diag, diag.to_string()))
                .collect();
            diags.sort_by(|(a, message_a), (b, message_b)| {
                let a_span = a.span();
                let b_span = b.span();
                (a_span.start, a_span.end, a.code(), message_a).cmp(&(
                    b_span.start,
                    b_span.end,
                    b.code(),
                    message_b,
                ))
            });
            let diagnostics = diags
                .into_iter()
                .filter_map(|(diag, message)| {
                    let is_redmod_capability = diag.code() == "REDMOD_CAPABILITY";
                    let message = if is_redmod_capability {
                        format!("unsupported by IDE REDmod analyzer: {message}")
                    } else {
                        message
                    };
                    let code_description = is_redmod_capability
                        .then(|| REDMOD_SUBSET_DOCS_URL.parse().ok())
                        .flatten()
                        .map(|href| lsp::CodeDescription { href });
                    Some(lsp::Diagnostic {
                        range: span_range(diag.span(), file)?,
                        severity: Some(if diag.is_error() {
                            lsp::DiagnosticSeverity::ERROR
                        } else {
                            lsp::DiagnosticSeverity::WARNING
                        }),
                        code: Some(lsp::NumberOrString::String(diag.code().into())),
                        code_description,
                        source: Some("redscript".into()),
                        message,
                        related_information: {
                            let related: Vec<_> = diag
                                .related_locations()
                                .filter_map(|(span, message)| {
                                    let file = sources.get(span.file)?;
                                    Some(lsp::DiagnosticRelatedInformation {
                                        location: lsp::Location {
                                            uri: ctx.uri(file.path()).ok()?,
                                            range: span_range(span, file)?,
                                        },
                                        message: message.into(),
                                    })
                                })
                                .collect();
                            (!related.is_empty()).then_some(related)
                        },
                        tags: diagnostic_tags(diag, ctx),
                        ..Default::default()
                    })
                })
                .collect();
            batch.by_file.insert(path.to_owned(), diagnostics);
        }
        Ok(())
    }

    fn expr_at<A>(
        &self,
        loc: CodeLocation<'_>,
        cb: impl Fn(ExprAt<'_, '_>) -> anyhow::Result<A>,
        ctx: &LspContext,
    ) -> anyhow::Result<A> {
        self.expr_at_with(loc, None, None, cb, ctx)
    }

    #[cfg(test)]
    fn patched_expr_at<A>(
        &self,
        loc: CodeLocation<'_>,
        cb: impl Fn(ExprAt<'_, '_>) -> anyhow::Result<A>,
        ctx: &LspContext,
    ) -> anyhow::Result<A> {
        let pos = loc.pos() as usize;
        let contents = loc.doc().buffer().contents().to_string();
        let end = contents
            .get(pos..)
            .and_then(|suffix| suffix.chars().next())
            .map_or(pos, |ch| pos + ch.len_utf8());
        self.expr_at_with(loc, Some(pos..end), None, cb, ctx)
    }

    fn expr_at_with<A>(
        &self,
        loc: CodeLocation<'_>,
        patch: Option<Range<usize>>,
        source: Option<String>,
        cb: impl Fn(ExprAt<'_, '_>) -> anyhow::Result<A>,
        ctx: &LspContext,
    ) -> anyhow::Result<A> {
        anyhow::ensure!(
            Dialect::of(loc.doc().path()).is_some(),
            "unsupported source extension"
        );
        let path = dialect::identity(loc.doc().path());
        let workspace = self.resolve_file(&path).as_workspace().is_some();
        let base = if workspace {
            &self.workspace_snapshot
        } else {
            self.standalone_snapshots
                .get(&path)
                .unwrap_or(&self.workspace_snapshot)
        };
        ctx.logger().verbose(|| {
            format!(
                "Query path={} dialect={:?} byte_offset={} version={:?} workspace={} generation={} source_files={} overlays={} speculative_patch={patch:?}",
                path.display(),
                Dialect::of(&path),
                loc.pos(),
                loc.doc().buffer().version(),
                workspace,
                self.generation,
                base.borrow_file_ids().len(),
                self.overlays.len(),
            )
        });
        if patch.is_none()
            && let Some(&id) = base.borrow_file_ids().get(&path)
            && base.with_sources(|sources| {
                sources
                    .get(id)
                    .is_some_and(|file| file.source() == loc.doc().buffer().contents())
            })
        {
            ctx.logger()
                .verbose(|| "Query analysis=reused active snapshot".to_owned());
            return base.query_at(id, loc.pos(), cb, ctx);
        }
        ctx.logger()
            .verbose(|| "Query analysis=speculative snapshot".to_owned());
        // A query owns its storage; speculative sources never enter the active cache.
        let sources = ast::SourceMap::new();
        if workspace {
            // Every active file path was canonicalized when it entered the
            // cache, so skip the current file by id instead of re-resolving it.
            let skip = base.borrow_file_ids().get(&path).copied();
            base.with_sources(|active| {
                for (id, file) in active.files() {
                    if Some(id) != skip && base.borrow_file_ids().contains_key(file.path()) {
                        sources.push_back(file.path(), file.source());
                    }
                }
            });
        }
        let mut contents = source.unwrap_or_else(|| loc.doc().buffer().contents().to_string());
        if let Some(range) = patch {
            contents.replace_range(range.clone(), &" ".repeat(range.len()));
            if Dialect::of(&path) == Some(Dialect::Redmod)
                && repair_completion_terminator(&mut contents, range)
            {
                ctx.logger().verbose(|| {
                    "Query recovery=inserted speculative REDmod statement terminator".to_owned()
                });
            }
        }

        let id = sources.push_back(&path, contents);
        cancelled()?;
        // `query_at` selects the enclosing function at `loc.pos().saturating_sub(1)`,
        // so the single-function lowering must use the same byte.
        let target = QueryTarget {
            file: id,
            pos: loc.pos().saturating_sub(1),
        };
        let query_snapshot = AnalysisSnapshot::from_sources_with(
            base.borrow_base().clone(),
            sources,
            AnalysisMode::Query(target),
        )?;
        cancelled()?;
        query_snapshot.query_at(id, loc.pos(), cb, ctx)
    }

    /// Applies an overlay for a single document without triggering a rebuild.
    ///
    /// Returns whether the dialect is supported; an unsupported path is left
    /// untouched.
    fn apply_document_overlay(
        &mut self,
        path: &Path,
        buffer: Option<&crate::buffers::Buffer>,
        ctx: &LspContext,
    ) -> bool {
        let path = dialect::identity(path);
        if Dialect::of(&path).is_none() {
            if buffer.is_some()
                && let Some(ext) = path.extension().and_then(|ext| ext.to_str())
                && ext.eq_ignore_ascii_case("reds")
                && self.warned_extensions.insert(path.clone())
            {
                let message = format!(
                    "File '{}' uses uppercase extension '.{ext}'; community REDscript requires lowercase '.reds', so this file will not be analyzed.",
                    path.display(),
                );
                ctx.logger().warn(&message);
                ctx.show_message(lsp::MessageType::WARNING, message);
            }
            return false;
        }
        if let Some(buffer) = buffer {
            self.overlays.insert(
                path,
                Overlay {
                    text: Arc::from(buffer.contents().to_string()),
                    version: buffer.version().unwrap_or(0),
                },
            );
        } else {
            self.overlays.remove(&path);
            self.standalone_snapshots.remove(&path);
            self.tracked_standalone_paths.remove(&path);
            // A closed standalone file is no longer analyzed, so its cached
            // quick fixes would otherwise linger forever.
            if self.resolve_file(&path).as_workspace().is_none() {
                self.cached_fixes.remove(&path);
            }
        }
        true
    }
}

impl LanguageServer for RedscriptLanguageServer {
    fn watch_roots(&self) -> Vec<PathBuf> {
        let mut roots: Vec<_> = self
            .workspace_folders
            .keys()
            .map(|path| dialect::identity(path))
            .chain(
                self.workspace_folders
                    .values()
                    .flat_map(|workspace| workspace.roots.clone()),
            )
            .collect();
        roots.sort();
        roots.dedup();
        roots
    }

    fn document_changed(
        &mut self,
        path: PathBuf,
        buffer: Option<&crate::buffers::Buffer>,
        ctx: &LspContext,
    ) -> anyhow::Result<()> {
        // Closing a workspace document must restore disk contents; closing a
        // standalone document just drops it. Open/change use known sources;
        // filesystem notifications refresh discovery.
        let workspace = self.is_workspace_document(&path);
        if self.apply_document_overlay(&path, buffer, ctx) {
            let reload = buffer.is_none() && workspace;
            self.rebuild_scoped(ctx, reload, workspace, !workspace)?;
        }
        Ok(())
    }

    fn documents_changed(
        &mut self,
        documents: &[(PathBuf, Option<&crate::buffers::Buffer>)],
        ctx: &LspContext,
    ) -> anyhow::Result<()> {
        // Apply every overlay first so a batch of edits sharing sources rebuilds
        // exactly once instead of once per changed document, and only rebuild the
        // partitions the batch actually touched.
        let mut workspace_dirty = false;
        let mut standalone_dirty = false;
        let mut reload = false;
        let mut applied = false;
        for (path, buffer) in documents {
            let workspace = self.is_workspace_document(path);
            if self.apply_document_overlay(path, *buffer, ctx) {
                applied = true;
                reload |= buffer.is_none() && workspace;
                workspace_dirty |= workspace;
                standalone_dirty |= !workspace;
            }
        }
        if applied {
            self.rebuild_scoped(ctx, reload, workspace_dirty, standalone_dirty)?;
        }
        Ok(())
    }

    fn files_changed(&mut self, _paths: Vec<PathBuf>, ctx: &LspContext) -> anyhow::Result<()> {
        dialect::clear_path_caches();
        self.reload_workspaces();
        self.rebuild(ctx)
    }

    fn check(
        &mut self,
        path: PathBuf,
        ctx: &LspContext,
    ) -> anyhow::Result<Option<DiagnosticBatch>> {
        self.check_cancellable(path, ctx, &|| false)
    }

    fn check_cancellable(
        &mut self,
        path: PathBuf,
        ctx: &LspContext,
        should_abort: &(dyn Fn() -> bool + Sync),
    ) -> anyhow::Result<Option<DiagnosticBatch>> {
        if path.file_name().is_some_and(|name| name == ".redscript") {
            // Reload configuration before the abort check so a superseded check
            // that still runs is cheap; the newer check reuses the reload.
            dialect::clear_path_caches();
            self.reload_workspaces();
            if should_abort() {
                return Ok(None);
            }
            self.rebuild(ctx)?;
            return self.collect_diagnostic_batch(ctx, should_abort);
        }

        let path = dialect::identity(&path);
        if self.resolve_file(&path).as_workspace().is_none()
            && Dialect::of(&path).is_some()
            && path.is_file()
        {
            self.tracked_standalone_paths.insert(path);
        }
        // A newer save already superseded this check, and it will rebuild the
        // snapshot it publishes; skip the filesystem scan here.
        if should_abort() {
            return Ok(None);
        }
        self.rebuild(ctx)?;
        self.collect_diagnostic_batch(ctx, should_abort)
    }

    fn startup_diagnostics(
        &mut self,
        ctx: &LspContext,
        should_abort: &(dyn Fn() -> bool + Sync),
    ) -> anyhow::Result<Option<DiagnosticBatch>> {
        self.collect_diagnostic_batch(ctx, should_abort)
    }

    fn change_workspace_folders(
        &mut self,
        added: Vec<PathBuf>,
        removed: Vec<PathBuf>,
        ctx: &LspContext,
    ) -> anyhow::Result<()> {
        dialect::clear_path_caches();
        let removed: Vec<PathBuf> = removed
            .into_iter()
            .map(|folder| dialect::identity(&folder))
            .collect();
        let added: Vec<PathBuf> = added
            .into_iter()
            .map(|folder| dialect::identity(&folder))
            .collect();
        for folder in removed {
            self.workspace_folders.remove(&folder);
        }
        // Load each added folder once; the reload below reuses these results and
        // only re-reads folders that were already present.
        let preloaded: HashMap<PathBuf, LoadedWorkspace> = added
            .into_iter()
            .map(|dir| {
                let loaded = WorkspaceConfig::load(&dir, self.workspace_folders.get(&dir));
                (dir, loaded)
            })
            .collect();
        for (dir, loaded) in &preloaded {
            self.workspace_folders
                .insert(dir.clone(), loaded.workspace.clone());
        }
        self.reload_workspaces_with(&preloaded);
        self.rebuild(ctx)
    }

    fn hover(
        &self,
        loc: CodeLocation<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<Option<lsp_types::Hover>> {
        self.hover_at(loc, ctx)
    }

    fn completion(
        &self,
        loc: CodeLocation<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<Arc<lsp_types::CompletionResponse>> {
        self.completion_at(loc, ctx)
    }

    fn completion_for_client(
        &self,
        loc: CodeLocation<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<Arc<lsp_types::CompletionResponse>> {
        RedscriptLanguageServer::completion_for_client(self, loc, ctx)
    }

    fn completion_resolve(
        &self,
        item: lsp::CompletionItem,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::CompletionItem> {
        RedscriptLanguageServer::completion_resolve(self, item, ctx)
    }

    fn goto_definition(
        &self,
        loc: CodeLocation<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp_types::GotoDefinitionResponse> {
        self.definition_at(loc, ctx)
    }

    fn document_symbols(
        &self,
        doc: Document<'_>,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp::DocumentSymbolResponse> {
        RedscriptLanguageServer::document_symbols(self, doc, ctx)
    }

    fn workspace_symbol(
        &self,
        query: &str,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp_types::WorkspaceSymbolResponse> {
        self.workspace_symbols(query, ctx)
    }

    fn format(
        &self,
        doc: Document<'_>,
        tab_size: u16,
        ctx: &LspContext,
    ) -> anyhow::Result<Vec<lsp_types::TextEdit>> {
        self.format_document(doc, tab_size, ctx)
    }

    fn code_action(
        &self,
        path: PathBuf,
        span: Range<u32>,
        context: lsp::CodeActionContext,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp_types::CodeActionResponse> {
        self.code_action(path, span, context, ctx)
    }

    fn code_action_resolve(
        &self,
        action: lsp::CodeAction,
        ctx: &LspContext,
    ) -> anyhow::Result<lsp_types::CodeAction> {
        self.code_action_resolve(action, ctx)
    }
}

#[cfg(test)]
mod tests;
