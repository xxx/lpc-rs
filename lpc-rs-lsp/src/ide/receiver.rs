//! Project-specific return type hints are for navigation, never for edits.
use std::{
    collections::HashMap,
    path::{Component, Path, PathBuf},
};

use lpc_rs::{
    compiler::lexer::{LexWrapper, Token},
    interpreter::efun::EFUN_PROTOTYPES,
};
use lpc_rs_errors::span::HasSpan;
use lsp_types::SymbolKind;
use serde_json::Value;

use super::{
    Index,
    index::{Files, object},
    syntax::{Source, Span},
    valid_name,
};

pub(super) enum Receiver {
    Known(PathBuf),
    MissingLiteral,
    Hint(PathBuf),
}

impl Receiver {
    pub fn path(&self) -> Option<&Path> {
        match self {
            Self::Known(path) | Self::Hint(path) => Some(path),
            Self::MissingLiteral => None,
        }
    }
}

// A missing method name can leave the arrow outside the call's syntax node.
fn before_arrow(prefix: &str) -> Option<&str> {
    let text = prefix.trim_end().strip_suffix("->")?.trim_end();
    if let Some(s) = text.strip_suffix('"') {
        return Some(&text[s.rfind('"')?..]);
    }
    if !text.ends_with(')') {
        return text
            .rsplit(|c: char| !(c.is_alphanumeric() || c == '_'))
            .next();
    }
    let mut opens = Vec::new();
    let mut start = None;
    let mut previous = None;
    let mut qualifier = None;
    let mut last = None;
    for token in LexWrapper::new(text, 0).flatten() {
        let span = token.span();
        match token {
            Token::LParen(_) => opens.push(previous.take()),
            Token::RParen(_) => start = opens.pop()?,
            _ => {}
        }
        previous = match token {
            Token::Id(_) if !matches!(last, Some(Token::CallOther(_) | Token::Dot(_))) => {
                if matches!(last, Some(Token::ColonColon(_))) {
                    qualifier
                } else {
                    Some(span.l())
                }
            }
            _ => None,
        };
        qualifier = match (&last, &token) {
            (Some(Token::Efun(s)), Token::ColonColon(_)) => Some(s.l()),
            _ => None,
        };
        last = Some(token);
    }
    Some(&text[start?..])
}

fn call(expression: &str) -> Option<(&str, bool)> {
    if !expression.ends_with(')') {
        return None;
    }
    let mut tokens = LexWrapper::new(expression, 0);
    let first = tokens.next()?.ok()?;
    let explicit = matches!(first, Token::Efun(_));
    let name = if explicit {
        if !matches!(tokens.next()?, Ok(Token::ColonColon(_))) {
            return None;
        }
        tokens.next()?.ok()?
    } else {
        first
    };
    if !matches!(name, Token::Id(_)) || !matches!(tokens.next()?, Ok(Token::LParen(_))) {
        return None;
    }
    let mut depth = 1;
    for token in tokens {
        match token.ok()? {
            Token::LParen(_) => depth += 1,
            Token::RParen(span) => {
                depth -= 1;
                if depth == 0 {
                    return (span.r() == expression.len())
                        .then_some((&expression[name.span().l()..name.span().r()], explicit));
                }
            }
            _ => {}
        }
    }
    None
}

impl Index {
    pub fn configure_receivers(&mut self, options: &Value) {
        let Some(map) = options.get("receiver_types") else {
            return;
        };
        let Some(map) = map.as_object() else {
            eprintln!(
                "lpc-rs-lsp: receiver_types must map function names to absolute LPC object paths"
            );
            return;
        };
        let mut hints = HashMap::new();
        for (name, value) in map {
            if name != "this_object"
                && valid_name(name)
                && let Some(path) = value.as_str().and_then(|raw| self.hint_path(raw))
            {
                hints.insert(name.to_owned(), path);
            } else {
                eprintln!(
                    "lpc-rs-lsp: ignoring invalid or missing receiver_types entry for {name}"
                );
            }
        }
        self.load(hints.values().cloned().collect());
        self.receiver_types = hints;
    }

    fn hint_path(&self, raw: &str) -> Option<PathBuf> {
        let relative = raw.strip_prefix('/')?;
        if relative.is_empty()
            || Path::new(relative)
                .components()
                .any(|part| !matches!(part, Component::Normal(_)))
        {
            return None;
        }
        let path = object(self.root.join(relative)).canonicalize().ok()?;
        (path.starts_with(&self.root) && path.is_file()).then_some(path)
    }

    pub(super) fn receiver(&self, files: &Files, source: &Source, word: &Span) -> Option<Receiver> {
        let receiver = if let Some(member) = source.members.get(&word.start) {
            if let Some((name, path)) = self
                .analysis
                .get(&source.path)
                .and_then(|a| a.receivers.get(&member.end))
                && name == &source.text[word.clone()]
            {
                return Some(Receiver::Known(path.clone()));
            }
            &source.text[member.receiver.clone()]
        } else {
            before_arrow(&source.text[..word.start])?
        };
        let mut expression = receiver.trim();
        let mut visible = None;
        let mut called = false;
        for _ in 0..12 {
            if let Some(inner) = expression
                .strip_prefix('(')
                .and_then(|s| s.strip_suffix(')'))
            {
                expression = inner.trim();
                continue;
            }
            if !called
                && let Some(literal) = expression
                    .strip_prefix('"')
                    .and_then(|s| s.strip_suffix('"'))
            {
                // A missing literal still names a specific object, even before the next compiler check.
                if !literal.starts_with('/') || literal.contains(['"', '\\']) {
                    return Some(Receiver::MissingLiteral);
                }
                let path = object(self.root.join(literal.trim_start_matches('/')));
                let target = path
                    .canonicalize()
                    .ok()
                    .or_else(|| self.open.contains_key(&path).then_some(path))
                    .filter(|p| p.starts_with(&self.root));
                return Some(target.map_or(Receiver::MissingLiteral, Receiver::Known));
            }
            let mut explicit = false;
            if let Some((name, efun)) = call(expression) {
                if called {
                    return None;
                }
                expression = name;
                called = true;
                explicit = efun;
            }
            if called && expression == "this_object" {
                return Some(Receiver::Known(source.path.clone()));
            }
            if expression.is_empty() || !expression.chars().all(|c| c.is_alphanumeric() || c == '_')
            {
                return None;
            }
            let candidates = visible.get_or_insert_with(|| self.visible(files, source, &(0..0)));
            if !explicit {
                let mut macros = candidates
                    .iter()
                    .filter(|(f, s)| s.kind == SymbolKind::CONSTANT && f.name(s) == expression);
                if let Some((_, symbol)) = macros.next() {
                    if macros.next().is_some() {
                        return None;
                    }
                    expression = symbol
                        .detail
                        .strip_prefix("#define ")?
                        .strip_prefix(expression)?
                        .strip_prefix(' ')?
                        .trim();
                    continue;
                }
                if source
                    .symbols
                    .iter()
                    .any(|s| s.visible_at(word.start) && source.name(s) == expression)
                    || (EFUN_PROTOTYPES.contains_key(expression)
                        && candidates
                            .iter()
                            .any(|(file, s)| file.name(s) == expression))
                {
                    return None;
                }
            }
            if !called {
                return None;
            }
            return self
                .receiver_types
                .get(expression)
                .cloned()
                .map(Receiver::Hint);
        }
        None
    }
}
