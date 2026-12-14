use std::{
    collections::{BTreeMap, BTreeSet},
    path::PathBuf,
    sync::Arc,
};

use codespan_reporting::diagnostic::{
    Diagnostic as CompilerDiagnostic, Label, LabelStyle, Severity,
};
use lpc_rs::compiler::{Compiler, CompilerBuilder};
use lpc_rs_core::lpc_path::LpcPath;
use lpc_rs_errors::{
    LpcError,
    source_map::{DiagnosticSources, FileId, SourceMap},
};
use lpc_rs_utils::config::Config;
use lsp_types::{
    Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity, Location, Range, Uri,
};

use crate::documents::{Documents, Overlay, file_uri, range};

pub type Reports = BTreeMap<Uri, Vec<Diagnostic>>;

#[derive(Clone)]
pub struct Check {
    pub generation: u64,
    pub documents: Documents,
}

#[cfg(test)]
async fn check(job: &Check, config: Arc<Config>) -> Reports {
    let mut index = crate::ide::Index::new(config.clone());
    index.sync(&job.documents);
    let candidates = crate::ide::include_candidates(&index.files.read(), &job.documents);
    check_with_analysis(job, config, candidates).await.0
}

pub async fn check_with_analysis(
    job: &Check,
    config: Arc<Config>,
    candidates: BTreeSet<PathBuf>,
) -> (Reports, crate::ide::analysis::Analysis) {
    let mut analysis = crate::ide::analysis::Analysis::new();
    let reports = run(job, config, &mut analysis, candidates).await;
    (reports, analysis)
}

async fn run(
    job: &Check,
    config: Arc<Config>,
    analysis: &mut crate::ide::analysis::Analysis,
    candidates: BTreeSet<PathBuf>,
) -> Reports {
    let sources = DiagnosticSources::scoped();
    let overlay = Arc::new(Overlay::new(&job.documents));
    let mut builder = CompilerBuilder::default();
    builder
        .config(config.clone())
        .source_reader(Some(overlay.clone()))
        .diagnostic_sources(sources.clone());
    let mut reports = Reports::new();
    for (uri, document) in &job.documents {
        if crate::owners::is_object(&document.path) {
            reports.entry(uri.clone()).or_default();
        }
    }
    let Some(first) = reports.keys().next().cloned() else {
        return reports;
    };
    let compiler = match builder.build() {
        Ok(compiler) => compiler,
        Err(error) => {
            record(&mut reports, &error, &first, &sources.read(), &config);
            return reports;
        }
    };
    let mut roots =
        crate::owners::roots(&job.documents, &config, &compiler, &overlay, candidates).await;
    let sefun_path = config
        .simul_efun_source()
        .map(|path| config.paths().source(&path).server().to_owned());
    if let Some(path) = &sefun_path
        && roots.keys().any(|root| root != path)
    {
        match compiler.compile_file(LpcPath::new_server(path)).await {
            Ok(compiled) => {
                for group in &compiled.warnings {
                    for warning in &group.warnings {
                        record(&mut reports, warning, &first, &sources.read(), &config);
                    }
                }
                builder.simul_efuns(Some(Arc::new(compiled.program)));
                // A closed simul-efun parent has already checked its fragments.
                if roots
                    .get(path)
                    .is_some_and(|(uri, _)| !job.documents.contains_key(uri))
                {
                    roots.remove(path);
                }
            }
            Err(error) => {
                let uri = file_uri(path).unwrap_or_else(|| first.clone());
                record(&mut reports, &error, &uri, &sources.read(), &config);
                return reports;
            }
        }
    }

    for (root, (uri, text)) in &roots {
        let path = LpcPath::new_server(root);
        if let Err(error) = config.validate_in_game_path(&path, None) {
            record(&mut reports, &error, uri, &sources.read(), &config);
            continue;
        }
        let compiler = if sefun_path.as_ref() == Some(root) {
            builder.clone().simul_efuns(None).build()
        } else {
            builder.build()
        };
        let compiler: Compiler = match compiler {
            Ok(compiler) => compiler,
            Err(error) => {
                record(&mut reports, &error, uri, &sources.read(), &config);
                continue;
            }
        };
        let mut contextual = Reports::new();
        let output = if job.documents.contains_key(uri) {
            &mut reports
        } else {
            &mut contextual
        };
        match compiler.analyze_string(path, text.as_ref()).await {
            Ok((mut program, context)) => {
                let resolved = crate::ide::analysis::collect(&mut program, &context).await;
                analysis.insert(root.clone(), resolved);
                for error in context.diagnostics.errors().iter().chain(
                    context
                        .inherited_warnings
                        .iter()
                        .flat_map(|group| &group.warnings),
                ) {
                    record(output, error, uri, &sources.read(), &config);
                }
            }
            Err(error) => record(output, &error, uri, &sources.read(), &config),
        }
        // Closed parents provide context without adding unrelated project diagnostics.
        for (target, diagnostics) in contextual {
            if job.documents.contains_key(&target) {
                let existing = reports.entry(target).or_default();
                for diagnostic in diagnostics {
                    if !existing.contains(&diagnostic) {
                        existing.push(diagnostic);
                    }
                }
            }
        }
    }
    reports
}

fn location(label: &Label<FileId>, sources: &SourceMap, config: &Config) -> Option<Location> {
    let source = sources.get(label.file_id).ok()?;
    let path = config.paths().resolve(source.name(), "/").ok()?;
    Some(Location {
        uri: file_uri(path.server())?,
        range: range(source.source(), label.range.clone()),
    })
}

fn convert(
    error: CompilerDiagnostic<FileId>,
    root: &Uri,
    sources: &SourceMap,
    config: &Config,
) -> (Uri, Diagnostic) {
    let primary = error
        .labels
        .iter()
        .position(|label| label.style == LabelStyle::Primary);
    let at = primary.and_then(|index| location(&error.labels[index], sources, config));
    let related: Vec<_> = error
        .labels
        .iter()
        .enumerate()
        .filter(|(index, _)| Some(*index) != primary)
        .filter_map(|(_, label)| {
            Some(DiagnosticRelatedInformation {
                location: location(label, sources, config)?,
                message: label.message.clone(),
            })
        })
        .collect();
    let mut message = error.message;
    for note in error.notes {
        message.push_str("\n\n");
        message.push_str(&note);
    }
    let uri = at
        .as_ref()
        .map_or_else(|| root.clone(), |at| at.uri.clone());
    let diagnostic = Diagnostic {
        range: at.map_or_else(Range::default, |at| at.range),
        severity: Some(match error.severity {
            Severity::Warning => DiagnosticSeverity::WARNING,
            Severity::Note | Severity::Help => DiagnosticSeverity::INFORMATION,
            Severity::Error | Severity::Bug => DiagnosticSeverity::ERROR,
        }),
        source: Some("lpc-rs".into()),
        message,
        related_information: (!related.is_empty()).then_some(related),
        ..Diagnostic::default()
    };
    (uri, diagnostic)
}

fn record(
    reports: &mut Reports,
    error: &LpcError,
    root: &Uri,
    sources: &SourceMap,
    config: &Config,
) {
    for error in error.to_diagnostics() {
        let (uri, diagnostic) = convert(error, root, sources, config);
        let diagnostics = reports.entry(uri).or_default();
        if !diagnostics.contains(&diagnostic) {
            diagnostics.push(diagnostic);
        }
    }
}

#[cfg(test)]
mod tests {
    use lpc_rs_utils::config::ConfigBuilder;
    use lsp_types::Position;

    use super::*;
    use crate::documents::Document;

    fn open(job: &mut Check, path: std::path::PathBuf, text: &str) -> Uri {
        let uri = file_uri(&path).unwrap();
        job.documents.insert(
            uri.clone(),
            Document {
                path,
                version: 1,
                text: text.into(),
            },
        );
        uri
    }

    #[tokio::test]
    async fn diagnostic_metadata_preserves_severity_source_and_notes() {
        let dir = tempfile::tempdir().unwrap();
        let config = ConfigBuilder::default()
            .lib_dir(dir.path().to_string_lossy())
            .build()
            .unwrap();
        let root = file_uri(&dir.path().join("root.c")).unwrap();
        let sources = DiagnosticSources::scoped();
        for (severity, expected) in [
            (Severity::Bug, DiagnosticSeverity::ERROR),
            (Severity::Error, DiagnosticSeverity::ERROR),
            (Severity::Warning, DiagnosticSeverity::WARNING),
            (Severity::Note, DiagnosticSeverity::INFORMATION),
            (Severity::Help, DiagnosticSeverity::INFORMATION),
        ] {
            let error = CompilerDiagnostic::new(severity)
                .with_message("message")
                .with_notes(vec!["note".into()]);
            let (uri, diagnostic) = convert(error, &root, &sources.read(), &config);
            assert_eq!(uri, root);
            assert_eq!(diagnostic.range, Range::default());
            assert_eq!(diagnostic.severity, Some(expected));
            assert_eq!(diagnostic.source.as_deref(), Some("lpc-rs"));
            assert_eq!(diagnostic.message, "message\n\nnote");
            assert_eq!(diagnostic.related_information, None);
        }
    }

    #[tokio::test]
    async fn checks_unsaved_includes_and_inherits_and_maps_related_locations() {
        let dir = tempfile::tempdir().unwrap();
        let config = Arc::new(
            ConfigBuilder::default()
                .lib_dir(dir.path().to_string_lossy())
                .build()
                .unwrap(),
        );
        let mut job = Check {
            generation: 1,
            documents: Documents::new(),
        };
        let parent = open(
            &mut job,
            dir.path().join("parent.c"),
            "int inherited() { return 1; }\n",
        );
        let header = open(
            &mut job,
            dir.path().join("header.h"),
            "int duplicate;\nint duplicate;\n",
        );
        let root = open(
            &mut job,
            dir.path().join("root.c"),
            "inherit \"/parent\";\n#include \"header.h\"\nint f() { return inherited(); }\n",
        );
        let reports = check(&job, config.clone()).await;
        let errors = &reports[&header];
        let duplicate = errors
            .iter()
            .find(|error| error.message.contains("Redefinition"))
            .unwrap();
        assert_eq!(duplicate.range.start.line, 1);
        assert!(
            duplicate
                .related_information
                .as_ref()
                .unwrap()
                .iter()
                .any(|info| info.location.uri == header && info.location.range.start.line == 0)
        );
        job.documents.get_mut(&header).unwrap().text = "int duplicate;\n".into();
        let reports = check(&job, config).await;
        assert!(
            !reports
                .values()
                .flatten()
                .any(|error| error.severity == Some(DiagnosticSeverity::ERROR)),
            "{reports:?}"
        );
        assert!(reports[&parent].is_empty());
        assert!(reports[&root].is_empty());
    }

    #[tokio::test]
    async fn syntax_errors_use_utf16_positions() {
        let dir = tempfile::tempdir().unwrap();
        let config = Arc::new(
            ConfigBuilder::default()
                .lib_dir(dir.path().to_string_lossy())
                .build()
                .unwrap(),
        );
        let mut job = Check {
            generation: 1,
            documents: Documents::new(),
        };
        let text = "string value = \"💖\"; int x = ;\n";
        let root = open(&mut job, dir.path().join("root.c"), text);
        let reports = check(&job, config).await;
        let diagnostic = &reports[&root][0];
        assert_eq!(
            diagnostic.range.start,
            Position::new(
                0,
                text[..text.rfind(';').unwrap()].encode_utf16().count() as u32
            )
        );
    }

    #[tokio::test]
    async fn configured_includes_inherits_and_simul_efuns_are_checked_without_initializing() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("auto.h"), "#define AUTO_VALUE 3\n").unwrap();
        std::fs::write(dir.path().join("base.c"), "int inherited() { return 2; }\n").unwrap();
        std::fs::write(
            dir.path().join("sefun.c"),
            "int helper() { return 1; }\nvoid create() { write_file(\"/executed\", \"bad\"); }\n",
        )
        .unwrap();
        let config = Arc::new(
            ConfigBuilder::default()
                .lib_dir(dir.path().to_string_lossy())
                .auto_include_file("/auto.h")
                .auto_inherit_file("/base")
                .simul_efun_file("/sefun")
                .build()
                .unwrap(),
        );
        let mut job = Check {
            generation: 1,
            documents: Documents::new(),
        };
        let root = open(
            &mut job,
            dir.path().join("root.c"),
            "int result() { return helper() + inherited() + AUTO_VALUE; }\n",
        );
        let reports = check(&job, config).await;
        assert!(reports[&root].is_empty(), "{reports:?}");
        assert!(
            !reports
                .values()
                .flatten()
                .any(|diagnostic| diagnostic.severity == Some(DiagnosticSeverity::ERROR)),
            "{reports:?}"
        );
        assert!(!dir.path().join("executed").exists());
    }

    #[tokio::test]
    async fn simulated_efun_fragments_use_their_closed_parent_and_keep_real_errors() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(
            dir.path().join("files.h"),
            "#define REGISTRY \"/registry\"\n#define DAEMON \"/daemon\"\n",
        )
        .unwrap();
        std::fs::write(
            dir.path().join("simul.c"),
            "#include \"files.h\"\n#include \"helpers.c\"\n",
        )
        .unwrap();
        std::fs::write(dir.path().join("helpers.c"), "int stale = ;").unwrap();
        let config = Arc::new(
            ConfigBuilder::default()
                .lib_dir(dir.path().to_string_lossy())
                .simul_efun_file("/simul")
                .build()
                .unwrap(),
        );
        let mut job = Check {
            generation: 1,
            documents: Documents::new(),
        };
        let helper = open(
            &mut job,
            dir.path().join("helpers.c"),
            "mixed lookup(){return REGISTRY->get(DAEMON);}\n",
        );
        let reports = check(&job, config.clone()).await;
        assert!(reports[&helper].is_empty(), "{reports:?}");
        let other = open(
            &mut job,
            dir.path().join("other.c"),
            "mixed run(){return lookup();}\n",
        );
        let reports = check(&job, config.clone()).await;
        assert!(
            reports[&helper].is_empty() && reports[&other].is_empty(),
            "{reports:?}"
        );
        job.documents.remove(&other);
        job.documents.get_mut(&helper).unwrap().text =
            "mixed lookup(){\n return REGISTRY->get(UNDEFINED_NAME);\n}".into();
        let reports = check(&job, config).await;
        let actual = reports[&helper]
            .iter()
            .find(|d| d.message.contains("undefined variable `UNDEFINED_NAME`"))
            .unwrap();
        assert_eq!(actual.range.start, Position::new(1, 22));
        assert!(
            !reports[&helper]
                .iter()
                .any(|d| d.message.contains("undefined variable `REGISTRY`"))
        );
    }

    #[tokio::test]
    async fn inactive_includes_and_inheritance_do_not_suppress_standalone_checks() {
        let dir = tempfile::tempdir().unwrap();
        let config = Arc::new(
            ConfigBuilder::default()
                .lib_dir(dir.path().to_string_lossy())
                .build()
                .unwrap(),
        );
        let mut job = Check {
            generation: 1,
            documents: Documents::new(),
        };
        let fragment = open(
            &mut job,
            dir.path().join("part.c"),
            "int read_value(){return MISSING;}\n",
        );
        let parent = open(
            &mut job,
            dir.path().join("main.c"),
            "#define MISSING 1\n#if 0\n#include \"part.c\"\n#endif\nint main(){return 1;}\n",
        );
        let reports = check(&job, config.clone()).await;
        assert!(
            reports[&fragment]
                .iter()
                .any(|d| d.message.contains("MISSING"))
        );
        job.documents.get_mut(&parent).unwrap().text =
            "#define MISSING 1\n#include \"part.c\"\n".into();
        let reports = check(&job, config.clone()).await;
        assert!(
            reports[&fragment].is_empty() && reports[&parent].is_empty(),
            "{reports:?}"
        );
        job.documents.get_mut(&parent).unwrap().text = "inherit \"/part\";\n".into();
        let reports = check(&job, config).await;
        assert!(
            reports[&fragment]
                .iter()
                .any(|d| d.message.contains("MISSING"))
        );
    }

    #[tokio::test]
    async fn closed_nested_parents_are_discovered_and_share_unsaved_header_text() {
        let dir = tempfile::tempdir().unwrap();
        let config = Arc::new(
            ConfigBuilder::default()
                .lib_dir(dir.path().to_string_lossy())
                .build()
                .unwrap(),
        );
        let mut job = Check {
            generation: 1,
            documents: Documents::new(),
        };
        let fragment = open(
            &mut job,
            dir.path().join("part.c"),
            "int get(){return FROM_OWNER + HEADER_VALUE;}\n",
        );
        open(
            &mut job,
            dir.path().join("defs.h"),
            "#define HEADER_VALUE 3\n#include \"part.c\"\n",
        );
        std::fs::write(dir.path().join("wrapper.c"), "#include \"defs.h\"\n").unwrap();
        std::fs::write(
            dir.path().join("parent.c"),
            "#define FROM_OWNER 4\n#include \"wrapper.c\"\n",
        )
        .unwrap();
        let mut index = crate::ide::Index::new(config.clone());
        index.sync(&job.documents);
        let (done, finished) = flume::bounded(1);
        index.scan(move || done.send(()).unwrap());
        finished
            .recv_timeout(std::time::Duration::from_secs(5))
            .unwrap();
        let candidates = crate::ide::include_candidates(&index.files.read(), &job.documents);
        assert!(candidates.contains(&dir.path().join("parent.c")));
        let (reports, analysis) = check_with_analysis(&job, config, candidates).await;
        assert!(reports[&fragment].is_empty(), "{reports:?}");
        assert_eq!(analysis.len(), 1);
        assert!(analysis.contains_key(&dir.path().join("parent.c")));
    }

    #[tokio::test]
    async fn multiple_active_contexts_preserve_distinct_diagnostics_without_duplicates() {
        let dir = tempfile::tempdir().unwrap();
        let config = Arc::new(
            ConfigBuilder::default()
                .lib_dir(dir.path().to_string_lossy())
                .build()
                .unwrap(),
        );
        let mut job = Check {
            generation: 1,
            documents: Documents::new(),
        };
        let part = open(
            &mut job,
            dir.path().join("shared.c"),
            "int value(){return LOCAL + UNKNOWN;}\n",
        );
        for parent in ["first.c", "second.c"] {
            open(
                &mut job,
                dir.path().join(parent),
                "#define LOCAL 1\n#include \"shared.c\"\n",
            );
        }
        let reports = check(&job, config).await;
        let errors: Vec<_> = reports[&part]
            .iter()
            .filter(|d| d.message.contains("undefined variable"))
            .collect();
        assert_eq!(errors.len(), 1, "{reports:?}");
        assert!(errors[0].message.contains("UNKNOWN"));
    }

    #[tokio::test]
    async fn a_closed_parent_only_publishes_diagnostics_in_the_open_fragment() {
        let dir = tempfile::tempdir().unwrap();
        let config = Arc::new(
            ConfigBuilder::default()
                .lib_dir(dir.path().to_string_lossy())
                .build()
                .unwrap(),
        );
        let mut job = Check {
            generation: 1,
            documents: Documents::new(),
        };
        let part = open(
            &mut job,
            dir.path().join("part.c"),
            "int result(){return KNOWN + OOPS;}\n",
        );
        let path = dir.path().join("owner.c");
        std::fs::write(
            &path,
            "#define KNOWN 1\n#include \"part.c\"\nint unrelated(){return ANOTHER;}\n",
        )
        .unwrap();
        let (reports, _) = check_with_analysis(&job, config, BTreeSet::from([path])).await;
        assert_eq!(reports.len(), 1, "{reports:?}");
        assert!(
            reports[&part].iter().any(|d| d.message.contains("OOPS")),
            "{reports:?}"
        );
        assert!(!reports[&part].iter().any(|d| d.message.contains("KNOWN")));
    }

    #[tokio::test]
    async fn include_cycles_still_report_errors() {
        let dir = tempfile::tempdir().unwrap();
        let config = Arc::new(
            ConfigBuilder::default()
                .lib_dir(dir.path().to_string_lossy())
                .build()
                .unwrap(),
        );
        let mut job = Check {
            generation: 1,
            documents: Documents::new(),
        };
        open(
            &mut job,
            dir.path().join("first.c"),
            "#include \"second.c\"\n",
        );
        open(
            &mut job,
            dir.path().join("second.c"),
            "#include \"first.c\"\n",
        );
        let reports = check(&job, config).await;
        assert!(
            reports
                .values()
                .flatten()
                .any(|d| d.severity == Some(DiagnosticSeverity::ERROR)),
            "{reports:?}"
        );
    }
}
