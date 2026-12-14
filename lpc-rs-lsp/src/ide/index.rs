use super::syntax::{Link, Source, Span, Symbol, parse, parser};
use crate::documents::Documents;
use lpc_rs_core::lpc_path::LibRoot;
use lpc_rs_utils::config::Config;
use parking_lot::RwLock;
use std::{
    cell::RefCell,
    collections::{BTreeSet, HashMap, HashSet},
    fs,
    path::{Path, PathBuf},
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
};
use tree_sitter::Parser;

pub(crate) type Files = HashMap<PathBuf, Arc<Source>>;

pub struct Index {
    pub(super) analysis: super::analysis::Analysis,
    pub(super) receiver_types: HashMap<String, PathBuf>,
    pub files: Arc<RwLock<Files>>,
    pub root: PathBuf,
    includes: Vec<PathBuf>,
    pub(super) implicit: Vec<PathBuf>,
    pub(super) auto_include: Option<PathBuf>,
    auto_inherit: Option<PathBuf>,
    probes: RefCell<HashMap<PathBuf, Option<PathBuf>>>,
    pub(super) open: HashMap<PathBuf, i32>,
    pub(super) scanned: Arc<AtomicBool>,
    parser: Parser,
}

fn read(path: &Path, parser: &mut Parser) -> Option<Arc<Source>> {
    let metadata = path.metadata().ok()?;
    if !metadata.is_file() || metadata.len() > 2 * 1024 * 1024 {
        return None;
    }
    let text: Arc<str> = fs::read_to_string(path).ok()?.into();
    if text.contains('\0') {
        return None;
    }
    let tree = parse(parser, &text);
    Some(Arc::new(Source::new(path.to_owned(), text, &tree)))
}

pub(super) fn object(mut path: PathBuf) -> PathBuf {
    if path.extension().is_none_or(|s| s != "c") {
        let mut name = path.into_os_string();
        name.push(".c");
        path = PathBuf::from(name);
    }
    path
}

impl Index {
    pub fn new(config: &Config) -> Self {
        let root = PathBuf::from(config.lib_dir.as_str());
        let root = root.canonicalize().unwrap_or(root);
        let resolve = |s: &str| root.join(s.trim_start_matches('/'));
        let includes = config
            .system_include_dirs
            .iter()
            .map(|s| PathBuf::from(s.as_str()))
            .collect();
        let auto_include = config.auto_include_file.map(|s| resolve(&s));
        let auto_inherit = config.auto_inherit_file.map(|s| object(resolve(&s)));
        let implicit = [
            auto_include.clone(),
            auto_inherit.clone(),
            config.simul_efun_file.map(|s| object(resolve(&s))),
        ]
        .into_iter()
        .flatten()
        .collect();
        Self {
            files: Default::default(),
            root,
            includes,
            implicit,
            auto_include,
            auto_inherit,
            probes: RefCell::default(),
            open: HashMap::new(),
            scanned: Default::default(),
            parser: parser(),
            analysis: Default::default(),
            receiver_types: Default::default(),
        }
    }

    pub fn scan(&self, on_complete: impl FnOnce() + Send + 'static) {
        if self.root.parent().is_none() || self.root.as_os_str().is_empty() {
            return;
        }
        let scanned = self.scanned.clone();
        let files = Arc::downgrade(&self.files);
        let mut dirs = vec![self.root.clone()];
        std::thread::spawn(move || {
            let mut parser = parser();
            while let Some(dir) = dirs.pop() {
                let Ok(entries) = fs::read_dir(dir) else {
                    continue;
                };
                for entry in entries.flatten() {
                    let Some(files) = files.upgrade() else { return };
                    let Ok(kind) = entry.file_type() else {
                        continue;
                    };
                    let path = entry.path();
                    if kind.is_dir() {
                        if !entry.file_name().to_string_lossy().starts_with('.')
                            && !matches!(
                                entry.file_name().to_str(),
                                Some("target" | "node_modules" | "binaries")
                            )
                        {
                            dirs.push(path);
                        }
                    } else if kind.is_file()
                        && matches!(
                            path.extension().and_then(|s| s.to_str()),
                            Some("c" | "h" | "lpc")
                        )
                        && !files.read().contains_key(&path)
                        && let Some(source) = read(&path, &mut parser)
                    {
                        files.write().entry(path).or_insert(source);
                    }
                }
            }
            scanned.store(true, Ordering::Release);
            on_complete();
        });
    }

    pub(super) fn target(&self, source: &Source, link: &Link) -> Option<PathBuf> {
        if link.inherit
            && let Some(path) = self
                .analysis
                .get(&source.path)
                .and_then(|a| a.inherits.get(&link.end))
        {
            return Some(path.clone());
        }
        if link.path.is_empty() {
            return None;
        }
        let local = source.path.parent()?.strip_prefix(&self.root).ok()?;
        let probe = |dir: &Path| {
            let resolved = LibRoot::new(&self.root).resolve(&link.path, dir).ok()?;
            let mut path = resolved.server().to_owned();
            if link.inherit {
                path = object(path);
            }
            self.probes
                .borrow_mut()
                .entry(path)
                .or_insert_with_key(|path| {
                    let target = if self.open.contains_key(path) {
                        path.clone()
                    } else {
                        path.canonicalize().ok()?
                    };
                    target.starts_with(&self.root).then_some(target)
                })
                .clone()
        };
        if link.path.starts_with('/') || link.inherit {
            return probe(local);
        }
        let system = || self.includes.iter().find_map(|dir| probe(dir));
        if link.system {
            system().or_else(|| probe(local))
        } else {
            probe(local).or_else(system)
        }
    }

    pub fn sync(&mut self, documents: &Documents) {
        let mut queue = Vec::new();
        // Header priority can change even when the including buffer has not changed.
        self.probes.get_mut().clear();
        let paths_changed = self.open.len() != documents.len()
            || documents.values().any(|d| !self.open.contains_key(&d.path));
        for doc in documents.values() {
            if self.open.insert(doc.path.clone(), doc.version) == Some(doc.version)
                && self
                    .files
                    .read()
                    .get(&doc.path)
                    .is_some_and(|file| Arc::ptr_eq(&file.text, &doc.text))
            {
                continue;
            }
            let tree = parse(&mut self.parser, &doc.text);
            let source = Arc::new(Source::new(doc.path.clone(), doc.text.clone(), &tree));
            self.files.write().insert(doc.path.clone(), source);
            queue.push(doc.path.clone());
        }
        self.open.retain(|path, _| {
            if documents.values().any(|d| d.path == *path) {
                return true;
            }
            let disk = read(path, &mut self.parser);
            let mut files = self.files.write();
            files.remove(path);
            if let Some(source) = disk {
                files.insert(path.clone(), source);
            }
            false
        });
        if paths_changed {
            queue.extend(self.open.keys().cloned());
        } else if queue.is_empty() {
            return;
        }
        self.analysis.clear();
        queue.extend(self.implicit.iter().cloned());
        self.load(queue);
    }

    pub fn apply_analysis(&mut self, analysis: super::analysis::Analysis) {
        let queue = analysis
            .values()
            .flat_map(|r| {
                r.inherits
                    .values()
                    .chain(r.receivers.values().map(|(_, p)| p))
            })
            .cloned()
            .collect();
        self.analysis = analysis;
        self.load(queue);
    }

    pub(super) fn load(&mut self, mut queue: Vec<PathBuf>) {
        let mut seen = HashSet::new();
        while let Some(path) = queue.pop() {
            if seen.len() >= 512 {
                break;
            }
            if !seen.insert(path.clone()) {
                continue;
            }
            let mut source = self.files.read().get(&path).cloned();
            if source.is_none() && path.canonicalize().is_ok_and(|p| p.starts_with(&self.root)) {
                source = read(&path, &mut self.parser);
                if let Some(file) = &source {
                    self.files.write().insert(path, file.clone());
                }
            }
            if let Some(file) = source {
                queue.extend(
                    file.links
                        .iter()
                        .filter_map(|link| self.target(&file, link)),
                );
            }
        }
    }

    pub fn link_at(&self, source: &Source, at: usize) -> Option<PathBuf> {
        self.target(source, source.links.iter().find(|l| l.span.contains(&at))?)
    }

    pub fn prepare_receiver(&mut self, path: &Path, word: &Span) -> Option<PathBuf> {
        let target = {
            let files = self.files.read();
            let source = files.get(path)?;
            self.receiver(&files, source, word)?
        };
        if !self.files.read().contains_key(target.path()) {
            self.load(vec![target.path().to_owned()]);
        }
        match target {
            super::receiver::Receiver::Known(_) => None,
            super::receiver::Receiver::Hint(path) => Some(path),
        }
    }

    fn methods<'a>(
        &self,
        files: &'a Files,
        source: &Source,
        word: &Span,
    ) -> Vec<(&'a Source, &'a Symbol)> {
        let Some(target) = self.receiver(files, source, word) else {
            return vec![];
        };
        let mut methods = Vec::new();
        let mut stack = vec![target.path().to_owned()];
        let mut names = HashSet::new();
        let mut seen = HashSet::new();
        while let Some(path) = stack.pop() {
            let Some(file) = files.get(&path) else {
                continue;
            };
            if !seen.insert(path) {
                continue;
            }
            methods.extend(
                // Mudlibs may keep a native stub and an LPC implementation in separate branches.
                file.symbols
                    .iter()
                    .filter(|s| !s.native)
                    .chain(file.symbols.iter().filter(|s| s.native))
                    .filter(|s| {
                        s.kind == lsp_types::SymbolKind::FUNCTION
                            && !s.prototype
                            && names.insert(file.name(s))
                            && s.public
                    })
                    .map(|s| (file.as_ref(), s)),
            );
            stack.extend(
                file.links
                    .iter()
                    .filter(|link| !link.restricted)
                    .filter_map(|link| self.target(file, link)),
            );
        }
        methods
    }

    pub fn visible<'a>(
        &self,
        files: &'a Files,
        source: &'a Source,
        word: &Span,
    ) -> Vec<(&'a Source, &'a Symbol)> {
        let before = source.text[..word.start].trim_end();
        if source.members.contains_key(&word.start) || before.ends_with("->") {
            return self.methods(files, source, word);
        }
        if before.ends_with('.') {
            return vec![];
        }
        let namespace = crate::efuns::namespace(&source.text, before.len());
        if namespace == Some("efun") {
            return vec![];
        }
        let mut visible = Vec::new();
        let mut seen = HashSet::new();
        if namespace.is_none() {
            visible.extend(
                source
                    .symbols
                    .iter()
                    .filter(|s| s.visible_at(word.start))
                    .map(|s| (source, s)),
            );
            visible.sort_by_key(|(_, s)| std::cmp::Reverse(s.name.start));
        }
        let mut stack = Vec::new();
        if namespace.is_none() {
            stack.extend(self.implicit.iter().rev().map(PathBuf::as_path));
            stack.push(&source.path);
        } else {
            if namespace == Some("")
                && let Some(parent) = &self.auto_inherit
                && parent != &source.path
            {
                stack.push(parent);
            }
            let explicit = source
                .links
                .iter()
                .any(|link| link.inherit && link.namespace.as_deref() == namespace);
            for link in &source.links {
                if link.inherit
                    && let Some(target) = self.target(source, link)
                    && (namespace == Some("")
                        || link.namespace.as_deref() == namespace
                        || !explicit && target.file_stem().and_then(|s| s.to_str()) == namespace)
                    && let Some(file) = files.get(&target)
                {
                    stack.push(&file.path);
                }
            }
        }
        while let Some(path) = stack.pop() {
            if !seen.insert(path) {
                continue;
            }
            let Some(file) = files.get(path) else {
                continue;
            };
            visible.extend(
                file.symbols
                    .iter()
                    .filter(|s| {
                        s.scope.is_none()
                            && (namespace.is_none() || s.kind == lsp_types::SymbolKind::FUNCTION)
                            && !s.prototype
                            && (!s.private || file.path == source.path)
                    })
                    .map(|s| (file.as_ref(), s)),
            );
            for link in &file.links {
                if link.private && file.path != source.path {
                    continue;
                }
                if let Some(path) = self.target(file, link)
                    && let Some(dep) = files.get(&path)
                {
                    stack.push(&dep.path);
                }
            }
        }
        visible
    }
}

/// Walk backwards through textual includes, including intermediate headers.
/// Matching basenames gives a superset that the compiler narrows to actual reads.
pub(crate) fn include_candidates(files: &Files, documents: &Documents) -> BTreeSet<PathBuf> {
    let mut names: HashSet<_> = documents
        .values()
        .filter(|doc| crate::owners::is_object(&doc.path))
        .filter_map(|doc| doc.path.file_name().map(ToOwned::to_owned))
        .collect();
    let mut result = BTreeSet::new();
    if names.is_empty() {
        return result;
    }
    loop {
        let previous = names.len();
        for source in files.values() {
            if source.links.iter().any(|link| {
                !link.inherit
                    && Path::new(&link.path)
                        .file_name()
                        .is_some_and(|name| names.contains(name))
            }) {
                if let Some(name) = source.path.file_name() {
                    names.insert(name.to_owned());
                }
                if crate::owners::is_object(&source.path) {
                    result.insert(source.path.clone());
                }
            }
        }
        if previous == names.len() {
            return result;
        }
    }
}
