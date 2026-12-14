//! Attach leading comments to LPC functions and render them on demand.

use lsp_types::{MarkupContent, MarkupKind};
use tree_sitter::Node;

use super::syntax::{Source, Span, Symbol};

fn clean_lines(raw: &str) -> impl Iterator<Item = &str> {
    let block = raw.strip_prefix("/*").and_then(|s| s.strip_suffix("*/"));
    block.unwrap_or(raw).lines().map(move |line| {
        let line = line.trim();
        if block.is_some() {
            line.strip_prefix('*').unwrap_or(line).trim()
        } else {
            line.strip_prefix("///")
                .or_else(|| line.strip_prefix("//"))
                .unwrap_or(line)
                .trim()
        }
    })
}

fn heading(line: &str) -> Option<(&str, &str)> {
    let (label, body) = line.split_once(':')?;
    if !label.trim().eq_ignore_ascii_case("function name") {
        return None;
    }
    let body = body.trim();
    let end = body
        .find(|c: char| !c.is_alphanumeric() && c != '_')
        .unwrap_or(body.len());
    let (name, rest) = body.split_at(end);
    let rest = rest
        .strip_prefix("()")
        .unwrap_or(rest)
        .trim_start_matches([' ', '.', ':', '-']);
    (!name.is_empty()).then_some((name, rest))
}

fn documented_name(raw: &str) -> Option<&str> {
    clean_lines(raw).find_map(|line| heading(line).map(|(name, _)| name))
}

fn preceding<'a>(node: Node<'a>, text: &str) -> Option<Node<'a>> {
    let prev = node.prev_named_sibling()?;
    let gap = &text[prev.end_byte()..node.start_byte()];
    if prev.kind() != "comment"
        || !gap.trim().is_empty()
        || prev.end_position().row + 1 < node.start_position().row
    {
        return None;
    }
    let prefix = &text[..prev.start_byte()];
    let line = prefix.rsplit('\n').next()?;
    line.trim().is_empty().then_some(prev)
}

fn comment(node: Node<'_>, text: &str) -> Option<Span> {
    let mut prev = preceding(node, text)?;
    let end = prev.end_byte();
    if text[prev.byte_range()].starts_with("//") {
        while let Some(line) = preceding(prev, text) {
            if !text[line.byte_range()].starts_with("//") {
                break;
            }
            prev = line;
        }
    }
    Some(prev.start_byte()..end)
}

pub(super) fn attached(node: Node<'_>, text: &str, name: &str) -> Option<Span> {
    if let Some(span) = comment(node, text) {
        return documented_name(&text[span.clone()])
            .is_none_or(|n| n == name)
            .then_some(span);
    }

    // Edge sometimes documents both the native stub and the LPC body above an #ifdef.
    let mut parent = node.parent()?;
    while matches!(parent.kind(), "preproc_else" | "preproc_elif") {
        parent = parent.parent()?;
    }
    if !matches!(parent.kind(), "preproc_ifdef" | "preproc_if") {
        return None;
    }
    while let Some(prev) = preceding(parent, text) {
        if !text[prev.byte_range()].starts_with("//#define") {
            break;
        }
        parent = prev;
    }
    let span = comment(parent, text)?;
    (documented_name(&text[span.clone()]) == Some(name)).then_some(span)
}

fn render(raw: &str) -> Option<MarkupContent> {
    let mut lines = Vec::new();
    for line in clean_lines(raw) {
        if let Some((_, summary)) = heading(line) {
            if !summary.is_empty() && !summary.starts_with('(') {
                lines.push(summary.to_owned());
            }
            continue;
        }
        if let Some((label, body)) = line.split_once(':') {
            let label = label.trim();
            match label.to_ascii_lowercase().as_str() {
                "function name" => continue,
                "description" => {
                    lines.push(body.trim().to_owned());
                    continue;
                }
                "arguments" | "parameters" | "returns" | "return" | "outputs" | "notes"
                | "note" | "ref" | "see also" | "example" | "examples" => {
                    lines.push(String::new());
                    lines.push(format!("**{label}**"));
                    if !body.trim().is_empty() {
                        lines.push(body.trim().to_owned());
                    }
                    continue;
                }
                _ => {}
            }
        }
        if let Some(param) = line.strip_prefix("@param ") {
            let (name, desc) = param
                .trim()
                .split_once(char::is_whitespace)
                .unwrap_or((param, ""));
            lines.push(format!("- `{name}` {}", desc.trim()));
        } else if let Some(desc) = line
            .strip_prefix("@return ")
            .or_else(|| line.strip_prefix("@returns "))
        {
            lines.push(String::new());
            lines.push(format!("**Returns** {}", desc.trim()));
        } else {
            lines.push(line.to_owned());
        }
    }
    let value = lines.join("  \n").trim().to_owned();
    if !value.chars().any(char::is_alphanumeric) {
        return None;
    }
    Some(MarkupContent {
        kind: MarkupKind::Markdown,
        value,
    })
}

impl Source {
    pub(super) fn documentation(&self, symbol: &Symbol) -> Option<MarkupContent> {
        render(&self.text[symbol.docs.clone()?])
    }
}
