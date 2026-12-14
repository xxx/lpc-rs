//! Select compilation units for .c files that are also textual includes.
use std::{
    collections::{BTreeMap, BTreeSet, HashSet},
    path::{Path, PathBuf},
    sync::Arc,
};

use lpc_rs::compiler::Compiler;
use lpc_rs_core::lpc_path::LpcPath;
use lpc_rs_utils::config::Config;
use lsp_types::Uri;

use crate::documents::{Documents, Overlay, file_uri};

pub type Roots = BTreeMap<PathBuf, (Uri, Arc<str>)>;

pub fn is_object(path: &Path) -> bool {
    path.extension().is_some_and(|ext| ext == "c")
}

/// Candidate paths come from syntax. Only the preprocessor can decide whether
/// an include is active, which directory won, and which nested files it read.
pub async fn roots(
    documents: &Documents,
    config: &Config,
    compiler: &Compiler,
    overlay: &Overlay,
    mut candidates: BTreeSet<PathBuf>,
) -> Roots {
    let mut roots: Roots = documents
        .iter()
        .filter(|(_, doc)| is_object(&doc.path))
        .map(|(uri, doc)| (doc.path.clone(), (uri.clone(), doc.text.clone())))
        .collect();
    if roots.is_empty() {
        return roots;
    }
    if let Some(path) = config.simul_efun_source() {
        candidates.insert(config.paths().source(&path).server().to_owned());
    }
    let mut parents = BTreeMap::new();
    let mut included = BTreeMap::new();
    for path in candidates {
        if (roots.len() == 1 && roots.contains_key(&path))
            || config
                .validate_in_game_path(&LpcPath::new_server(&path), None)
                .is_err()
        {
            continue;
        }
        let (uri, text) = if let Some(open) = roots.get(&path) {
            open.clone()
        } else {
            if !path
                .canonicalize()
                .is_ok_and(|p| p.starts_with(config.lib_dir.as_str()))
            {
                continue;
            }
            let Ok(text) = tokio::fs::read_to_string(&path).await else {
                continue;
            };
            let Some(uri) = file_uri(&path) else {
                continue;
            };
            (uri, text.into())
        };
        overlay.start_recording();
        // A broken fragment can end the scan early and still belongs to the parent.
        let _ = compiler
            .preprocess_string(LpcPath::new_server(&path), &*text)
            .await;
        let reads = overlay.finish_recording();
        if reads.iter().any(|read| roots.contains_key(read)) {
            parents.insert(path.clone(), (uri, text));
            included.insert(path, reads);
        }
    }
    // Only outermost parents supply a context. Keep standalone checks for cycles.
    let nested: HashSet<_> = included.values().flatten().collect();
    let mut covered = HashSet::new();
    for (path, parent) in parents {
        if !nested.contains(&path) {
            covered.extend(included[&path].iter().cloned());
            roots.insert(path, parent);
        }
    }
    roots.retain(|path, _| !covered.contains(path));
    roots
}
