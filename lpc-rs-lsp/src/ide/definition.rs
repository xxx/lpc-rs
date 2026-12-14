//! Definition requests can suggest several implementations without creating a binding.
use std::{cmp::Reverse, sync::Arc};

use lpc_rs::compiler::{CompilerBuilder, lexer::Token};
use lpc_rs_core::lpc_path::LpcPath;
use lpc_rs_errors::source_map::DiagnosticSources;
use lsp_types::{GotoDefinitionResponse, Location, Range};

use super::{Index, Source, find};
use crate::documents::file_uri;

impl Index {
    pub(super) async fn definition(
        &mut self,
        source: &Source,
        byte: usize,
    ) -> Option<GotoDefinitionResponse> {
        if let Some(path) = self.link_at(source, byte) {
            return Some(Location::new(file_uri(&path)?, Range::default()).into());
        }
        let word = source.word(byte)?;
        let name = &source.text[word.clone()];
        let receiver = self.prepare_receiver(&source.path, &word);
        let member = source.members.contains_key(&word.start);
        if member && receiver.is_none() {
            return self.method_candidates(source, name).await.map(Into::into);
        }

        let conditional_owner = {
            let files = self.files.read();
            let (owner, symbol) = find(&self.visible(&files, source, &word), name)?;
            if !symbol.conditional {
                return owner.location(symbol.name.clone()).map(Into::into);
            }
            files.get(&owner.path)?.clone()
        };
        self.active_method(&conditional_owner, name, member)
            .await
            .map(Into::into)
    }

    async fn method_candidates(&self, source: &Source, name: &str) -> Option<Vec<Location>> {
        // Release the workspace lock before reading any includes.
        let mut matches: Vec<Arc<Source>> = self
            .files
            .read()
            .values()
            .filter(|file| {
                file.path.starts_with(&self.root)
                    && file
                        .method_definitions()
                        .any(|s| s.public && file.name(s) == name)
            })
            .cloned()
            .collect();
        let proximity = |file: &Source| {
            Reverse(
                file.path
                    .components()
                    .zip(source.path.components())
                    .take_while(|(a, b)| a == b)
                    .count(),
            )
        };
        matches.sort_unstable_by(|a, b| {
            proximity(a)
                .cmp(&proximity(b))
                .then_with(|| a.path.cmp(&b.path))
        });
        let mut locations = Vec::new();
        for file in matches {
            if let Some(location) = self.active_method(&file, name, true).await {
                locations.push(location);
            }
        }
        (!locations.is_empty()).then_some(locations)
    }

    async fn active_method(
        &self,
        file: &Source,
        name: &str,
        public_only: bool,
    ) -> Option<Location> {
        let mut methods = file
            .method_definitions()
            .filter(|s| (!public_only || s.public) && file.name(s) == name);
        let first = methods.next()?;
        if !first.conditional {
            return file.location(first.name.clone());
        }

        let sources = DiagnosticSources::scoped();
        let compiler = CompilerBuilder::default()
            .config(self.config.clone())
            .source_reader(Some(self.overlay.clone()))
            .diagnostic_sources(sources.clone())
            .build()
            .ok()?;
        let path = LpcPath::new_server(&file.path);
        let input = self.config.paths().source_name(&path);
        let (tokens, _) = compiler
            .preprocess_string(path, file.text.as_ref())
            .await
            .ok()?;
        // Included files can emit the same identifier at the same byte offset.
        let map = sources.read();
        let active = std::iter::once(first).chain(methods).find(|symbol| {
            !symbol.conditional
                || tokens.iter().any(|token| {
                    let Token::Id(id) = token else { return false };
                    let span = id.0;
                    span.l() == symbol.name.start
                        && span.r() == symbol.name.end
                        && id.1 == name
                        && map
                            .get(span.file_id())
                            .is_ok_and(|src| src.name() == input.as_str())
                })
        })?;
        file.location(active.name.clone())
    }
}
