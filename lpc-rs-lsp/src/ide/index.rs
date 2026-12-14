use super::syntax::{Link, Source, Span, Symbol, parse, parser};
use crate::documents::Documents;
use lpc_rs_utils::config::Config;
use parking_lot::RwLock;
use std::{
    collections::{HashMap, HashSet},
    fs,
    path::{Path, PathBuf},
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
};
use tree_sitter::Parser;

pub(super) type Files = HashMap<PathBuf, Arc<Source>>;

pub struct Index {
    analysis: super::analysis::Analysis,
    pub files: Arc<RwLock<Files>>,
    pub root: PathBuf,
    includes: Vec<PathBuf>,
    implicit: Vec<PathBuf>,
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

fn object(mut path: PathBuf) -> PathBuf {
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
            .map(|s| resolve(s))
            .collect();
        let implicit = [
            config.auto_include_file.map(|s| resolve(&s)),
            config.auto_inherit_file.map(|s| object(resolve(&s))),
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
            open: HashMap::new(),
            scanned: Default::default(),
            parser: parser(),
            analysis: Default::default(),
        }
    }

    pub fn scan(&self) {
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
        });
    }

    fn target(&self, source: &Source, link: &Link) -> Option<PathBuf> {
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
        if let Some(target) = link.resolved.get() {
            return Some(target.clone());
        }
        let name = link.path.trim_start_matches('/');
        let mut dirs = vec![];
        if !link.path.starts_with('/') {
            if !link.system {
                dirs.push(source.path.parent()?);
            }
            if !link.inherit {
                dirs.extend(self.includes.iter().map(PathBuf::as_path));
            }
        }
        dirs.push(&self.root);
        dirs.into_iter().find_map(|dir| {
            let mut path = dir.join(name);
            if link.inherit {
                path = object(path);
            }
            let path = path
                .canonicalize()
                .ok()
                .or_else(|| self.open.contains_key(&path).then_some(path))?;
            if !path.starts_with(&self.root) {
                return None;
            }
            Some(link.resolved.get_or_init(|| path).clone())
        })
    }

    pub fn sync(&mut self, documents: &Documents) {
        let mut queue = Vec::new();
        let old_count = self.open.len();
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
        if queue.is_empty() && old_count == self.open.len() {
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

    fn load(&mut self, mut queue: Vec<PathBuf>) {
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

    pub fn prepare_receiver(&mut self, path: &Path, word: &Span) {
        let target = {
            let files = self.files.read();
            let Some(source) = files.get(path) else {
                return;
            };
            self.receiver_path(&files, source, word)
                .filter(|p| !files.contains_key(p))
        };
        if let Some(target) = target {
            self.load(vec![target]);
        }
    }

    fn receiver_path(&self, files: &Files, source: &Source, word: &Span) -> Option<PathBuf> {
        let receiver = if let Some(member) = source.members.get(&word.start) {
            if let Some((name, path)) = self
                .analysis
                .get(&source.path)
                .and_then(|a| a.receivers.get(&member.end))
                && name == &source.text[word.clone()]
            {
                return Some(path.clone());
            }
            &source.text[member.receiver.clone()]
        } else {
            let before = source.text[..word.start]
                .trim_end()
                .strip_suffix("->")?
                .trim_end();
            if before.ends_with("this_object()") {
                return Some(source.path.clone());
            }
            if let Some(prefix) = before.strip_suffix('"') {
                &before[prefix.rfind('"')?..]
            } else {
                before
                    .rsplit(|c: char| !(c.is_alphanumeric() || c == '_'))
                    .next()?
            }
        };
        let mut expression = receiver.trim();
        let mut visible = None;
        for _ in 0..12 {
            if expression == "this_object()" {
                return Some(source.path.clone());
            }
            if let Some(inner) = expression
                .strip_prefix('(')
                .and_then(|s| s.strip_suffix(')'))
            {
                expression = inner.trim();
                continue;
            }
            if let Some(literal) = expression
                .strip_prefix('"')
                .and_then(|s| s.strip_suffix('"'))
            {
                if !literal.starts_with('/') || literal.contains(['"', '\\']) {
                    return None;
                }
                let path = object(self.root.join(literal.trim_start_matches('/')));
                let canonical = path
                    .canonicalize()
                    .ok()
                    .or_else(|| self.open.contains_key(&path).then_some(path))?;
                return canonical.starts_with(&self.root).then_some(canonical);
            }
            if expression.is_empty() || !expression.chars().all(|c| c.is_alphanumeric() || c == '_')
            {
                return None;
            }
            let candidates = visible.get_or_insert_with(|| self.visible(files, source, &(0..0)));
            let mut macros = candidates.iter().filter(|(f, s)| {
                s.kind == lsp_types::SymbolKind::CONSTANT && f.name(s) == expression
            });
            let (_, symbol) = macros.next()?;
            if macros.next().is_some() {
                return None;
            }
            expression = symbol
                .detail
                .strip_prefix("#define ")?
                .strip_prefix(expression)?
                .strip_prefix(' ')?
                .trim();
        }
        None
    }

    fn methods<'a>(
        &self,
        files: &'a Files,
        source: &Source,
        word: &Span,
    ) -> Vec<(&'a Source, &'a Symbol)> {
        let Some(target) = self.receiver_path(files, source, word) else {
            return vec![];
        };
        let mut methods = Vec::new();
        let mut stack = vec![target];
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
                file.symbols
                    .iter()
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
        let namespace = before.strip_suffix("::").map(|s| {
            s.rsplit(|c: char| !(c.is_alphanumeric() || c == '_'))
                .next()
                .unwrap_or("")
        });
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
