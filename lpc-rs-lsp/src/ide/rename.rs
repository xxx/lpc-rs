//! Workspace rename only proposes edits for statically bound uses.
use lpc_rs::{
    compiler::lexer::{LexWrapper, Token},
    interpreter::efun::EFUN_PROTOTYPES,
};
use lsp_types::{SymbolKind, TextEdit};
use serde_json::{Map, Value, json};
use std::{fs, sync::atomic::Ordering};

use super::{Binding, Index, find, index::Files, valid_name};
use crate::documents::file_uri;

include!(concat!(env!("OUT_DIR"), "/driver_hooks.rs"));

fn reserved(name: &str) -> bool {
    EFUN_PROTOTYPES.contains_key(name)
        || DRIVER_HOOKS.contains(&name)
        || matches!(name, "reset" | "heart_beat")
}

fn indirect(text: &str, name: &str) -> bool {
    LexWrapper::new(text, 0).flatten().any(|token| match token {
        Token::DirectiveLine(line) => line
            .1
            .split(|c: char| !c.is_alphanumeric() && c != '_')
            .any(|word| word == name),
        Token::StringLiteral(value) => value.1 == name,
        _ => false,
    })
}

impl Index {
    pub(super) fn renameable(&self, (owner, symbol): Binding<'_>) -> bool {
        !owner.errors
            && owner.path.starts_with(&self.root)
            && !symbol.prototype
            && owner
                .path
                .extension()
                .is_some_and(|e| e == "c" || e == "lpc")
            && matches!(symbol.kind, SymbolKind::FUNCTION | SymbolKind::VARIABLE)
            && !reserved(owner.name(symbol))
            && (symbol.private || self.scanned.load(Ordering::Acquire))
    }

    pub(super) fn rename_project(
        &self,
        files: &Files,
        target: Binding<'_>,
        new: &str,
    ) -> Result<Value, String> {
        let (owner, symbol) = target;
        if !self.renameable(target) {
            return Err("Rename needs an indexed object, an ordinary declaration and a completed workspace scan".into());
        }
        let old = owner.name(symbol);
        if !valid_name(new) || reserved(new) || new == old {
            return Err("Choose a new LPC identifier that is not a built-in or driver hook".into());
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
