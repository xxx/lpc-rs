//! Workspace rename only proposes edits for statically bound uses.
use lpc_rs::{
    compiler::{
        lexer::{LexWrapper, Token},
        preprocessor::directive::{self, Directive, DirectiveKind},
    },
    interpreter::efun::EFUN_PROTOTYPES,
};
use lsp_types::{SymbolKind, TextEdit};
use serde_json::{Map, Value, json};
use std::{
    collections::{HashMap, HashSet},
    fs,
    path::Path,
    sync::atomic::Ordering,
};

use super::{Binding, Index, Source, find, index::Files, valid_name};
use crate::documents::file_uri;

include!(concat!(env!("OUT_DIR"), "/driver_hooks.rs"));

fn reserved(name: &str) -> bool {
    EFUN_PROTOTYPES.contains_key(name)
        || DRIVER_HOOKS.contains(&name)
        || matches!(name, "reset" | "heart_beat")
}

fn directive_mentions(line: &str, name: &str) -> bool {
    line.split(|c: char| !c.is_alphanumeric() && c != '_')
        .any(|word| word == name)
}

pub(super) fn macro_mentions(text: &str, name: &str) -> bool {
    if !text.contains('#') || !text.contains(name) {
        return false;
    }
    LexWrapper::new(text, 0).flatten().any(|token| {
        let Token::DirectiveLine(line) = token else {
            return false;
        };
        if directive::classify(&line.1) != DirectiveKind::Define
            || !directive_mentions(&line.1, name)
        {
            return false;
        }
        let Ok(Directive::Define {
            name: defined,
            params,
            body,
            ..
        }) = directive::parse(&line.1, line.0)
        else {
            return true;
        };
        if defined == name {
            return true;
        }
        if params.is_some_and(|args| args.iter().any(|arg| arg == name)) {
            return false;
        }
        LexWrapper::new(&body, 0).any(|token| match token {
            Ok(Token::Id(id)) => id.1 == name,
            Ok(Token::DirectiveLine(line)) => directive_mentions(&line.1, name),
            Err(_) => true,
            _ => false,
        })
    })
}

fn indirect(text: &str, name: &str) -> bool {
    LexWrapper::new(text, 0).flatten().any(|token| match token {
        Token::DirectiveLine(line) => directive_mentions(&line.1, name),
        Token::StringLiteral(value) => value.1 == name,
        _ => false,
    })
}

impl Index {
    fn includers<'a>(
        &'a self,
        files: &'a Files,
        source: &'a Source,
    ) -> impl Iterator<Item = &'a Source> {
        files
            .values()
            .filter(move |parent| {
                parent.links.iter().any(|link| {
                    !link.inherit
                        && Path::new(&link.path).file_name() == source.path.file_name()
                        && self.target(parent, link).as_deref() == Some(&source.path)
                })
            })
            .map(AsRef::as_ref)
    }

    // Macro bodies can be supplied by an includer or any header in the same compilation unit.
    pub(super) fn textual_sources<'a>(
        &'a self,
        files: &'a Files,
        owner: &'a Source,
    ) -> Vec<&'a Source> {
        let mut pending = vec![owner];
        let mut seen = HashSet::new();
        let mut contexts = Vec::new();
        while let Some(source) = pending.pop() {
            if seen.insert(&source.path) {
                contexts.push(source);
                pending.extend(self.includers(files, source));
            }
        }
        if let Some(header) = self.auto_include.as_ref().and_then(|p| files.get(p)) {
            contexts.push(header);
        }
        seen.clear();
        let mut sources = vec![];
        while let Some(source) = contexts.pop() {
            if !seen.insert(&source.path) {
                continue;
            }
            sources.push(source);
            contexts.extend(
                source
                    .links
                    .iter()
                    .filter(|link| !link.inherit)
                    .filter_map(|link| files.get(&self.target(source, link)?).map(AsRef::as_ref)),
            );
        }
        sources
    }

    // A descendant can acquire a conflicting declaration without a single use of the old name.
    fn check_descendants(&self, files: &Files, owner: &Source, new: &str) -> Result<(), String> {
        if !files.values().any(|file| {
            file.symbols
                .iter()
                .any(|s| s.scope.is_none() && file.name(s) == new)
        }) {
            return Ok(());
        }
        let mut reverse = HashMap::new();
        for file in files.values() {
            for link in &file.links {
                if let Some(path) = self.target(file, link) {
                    reverse
                        .entry(path)
                        .or_insert_with(Vec::new)
                        .push(file.as_ref());
                }
            }
        }
        let mut seen = HashSet::new();
        let mut pending = vec![owner];
        while let Some(source) = pending.pop() {
            if !seen.insert(&source.path) {
                continue;
            }
            if source.path != owner.path
                && find(&self.visible(files, source, &(0..0)), new).is_some()
            {
                return Err(format!(
                    "{new} conflicts with a declaration visible in {}",
                    source.path.display()
                ));
            }
            if self.implicit.contains(&source.path) {
                pending.extend(files.values().map(AsRef::as_ref));
            }
            if let Some(dependents) = reverse.get(&source.path) {
                pending.extend(dependents.iter().copied());
            }
        }
        Ok(())
    }

    pub(super) fn check_renameable(
        &self,
        files: &Files,
        (owner, symbol): Binding<'_>,
    ) -> Result<(), &'static str> {
        if !self.scanned.load(Ordering::Acquire) {
            return Err(
                "Wait for the workspace scan to finish before renaming a function or global",
            );
        }
        if owner.errors
            || !owner.path.starts_with(&self.root)
            || symbol.prototype
            || !owner
                .path
                .extension()
                .is_some_and(|e| e == "c" || e == "lpc")
            || !matches!(symbol.kind, SymbolKind::FUNCTION | SymbolKind::VARIABLE)
            || reserved(owner.name(symbol))
        {
            return Err(
                "Rename requires an unambiguous function or global declaration in a complete object",
            );
        }
        if symbol.private
            && (self.auto_include.as_ref() == Some(&owner.path)
                || self.includers(files, owner).next().is_some())
        {
            return Err(
                "The private declaration is in an included file. Renaming it alone could break its callers",
            );
        }
        Ok(())
    }

    pub(super) fn rename_project(
        &self,
        files: &Files,
        target: Binding<'_>,
        new: &str,
    ) -> Result<Value, String> {
        let (owner, symbol) = target;
        self.check_renameable(files, target)?;
        let old = owner.name(symbol);
        if !valid_name(new) || reserved(new) || new == old {
            return Err("Choose a new LPC identifier that is not a built-in or driver hook".into());
        }
        if symbol.private {
            for part in self.textual_sources(files, owner) {
                if part.path != owner.path
                    && (part.words.iter().any(|w| {
                        let n = &part.text[w.clone()];
                        n == old || n == new
                    }) || indirect(&part.text, old)
                        || indirect(&part.text, new))
                {
                    return Err(format!(
                        "An included source may use {old} or {new} in {}",
                        part.path.display()
                    ));
                }
            }
        } else {
            self.check_descendants(files, owner, new)?;
        }
        let mut changes = Map::new();
        for file in files.values() {
            if symbol.private && file.path != owner.path {
                continue;
            }
            if !file.text.contains(old) {
                continue;
            }
            if indirect(&file.text, old) {
                return Err(format!(
                    "A macro or string in {} may refer to {old}",
                    file.path.display()
                ));
            }
            if file.words.iter().any(|word| {
                &file.text[word.clone()] == old
                    && matches!(
                        self.receiver(files, file, word),
                        Some(super::receiver::Receiver::Hint(_))
                    )
            }) {
                return Err(format!(
                    "A use of {old} in {} depends on a receiver hint",
                    file.path.display()
                ));
            }
            let edits = self.occurrences(files, file, target, true);
            let candidates = file
                .words
                .iter()
                .filter(|w| &file.text[(*w).clone()] == old)
                .count();
            if candidates != edits.len() {
                return Err(format!(
                    "Cannot disambiguate every use of {old} in {}",
                    file.path.display()
                ));
            }
            if edits.is_empty() {
                continue;
            }
            if file.errors || !file.path.starts_with(&self.root) {
                return Err(format!("Cannot verify syntax in {}", file.path.display()));
            }
            if !self.open.contains_key(&file.path)
                && !fs::read_to_string(&file.path).is_ok_and(|s| s == *file.text)
            {
                return Err(format!(
                    "{} changed outside the editor. Refresh the index first",
                    file.path.display()
                ));
            }
            if file.words.iter().any(|w| &file.text[w.clone()] == new)
                || find(&self.visible(files, file, &(0..0)), new).is_some()
                || indirect(&file.text, new)
            {
                return Err(format!(
                    "{new} could conflict with a binding in {}",
                    file.path.display()
                ));
            }
            let uri = file_uri(&file.path).ok_or("Invalid file path")?;
            let edits: Vec<_> = edits
                .into_iter()
                .map(|r| TextEdit::new(r, new.into()))
                .collect();
            changes.insert(uri.as_str().into(), json!(edits));
        }
        if !changes.contains_key(
            file_uri(&owner.path)
                .ok_or("Invalid declaration path")?
                .as_str(),
        ) {
            return Err("Unable to confirm the declaration".into());
        }
        Ok(json!({"changes":changes}))
    }
}
