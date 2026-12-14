use std::{ops::Range, path::PathBuf, sync::Arc};

use lsp_types::{Location, SymbolKind};
use tree_sitter::{Node, Parser, Tree};

use crate::documents::{file_uri, range};

pub type Span = Range<usize>;

pub struct Symbol {
    pub name: Span,
    pub kind: SymbolKind,
    pub detail: String,
    pub scope: Option<Span>,
    pub private: bool,
    pub prototype: bool,
}

impl Symbol {
    pub fn visible_at(&self, offset: usize) -> bool {
        self.scope
            .as_ref()
            .is_some_and(|scope| scope.contains(&offset))
            && self.name.start <= offset
    }
}

pub struct Link {
    pub span: Span,
    pub path: String,
    pub namespace: Option<String>,
    pub inherit: bool,
    pub system: bool,
    pub resolved: std::sync::OnceLock<PathBuf>,
}

pub struct Source {
    pub path: PathBuf,
    pub text: Arc<str>,
    pub symbols: Vec<Symbol>,
    pub links: Vec<Link>,
    pub words: Vec<Span>,
    pub errors: bool,
}

pub fn parser() -> Parser {
    let mut parser = Parser::new();
    parser
        .set_language(&lpc_rs_lsp::LANGUAGE.into())
        .expect("bundled LPC grammar");
    parser
}

pub fn parse(parser: &mut Parser, text: &str) -> Tree {
    parser
        .parse(text, None)
        .expect("LPC parser has no cancellation callback")
}

pub fn visit(root: Node<'_>, mut f: impl FnMut(Node<'_>)) {
    let mut cursor = root.walk();
    loop {
        f(cursor.node());
        if cursor.goto_first_child() {
            continue;
        }
        while !cursor.goto_next_sibling() {
            if !cursor.goto_parent() {
                return;
            }
        }
    }
}

fn scope(mut node: Node<'_>) -> Option<Span> {
    loop {
        if matches!(
            node.kind(),
            "block"
                | "inline_closure"
                | "function_definition"
                | "foreach_statement"
                | "for_statement"
                | "ERROR"
        ) {
            return Some(node.byte_range());
        }
        node = node.parent()?;
    }
}

impl Source {
    pub fn new(path: PathBuf, text: Arc<str>, tree: &Tree) -> Self {
        let mut file = Self {
            path,
            text,
            symbols: vec![],
            links: vec![],
            words: vec![],
            errors: tree.root_node().has_error(),
        };
        visit(tree.root_node(), |node| {
            if node.is_missing() {
                return;
            }
            match node.kind() {
                "identifier" => {
                    let special = node.parent().is_some_and(|parent| {
                        let field = match parent.kind() {
                            "class_initializer" | "struct_member" => "name",
                            "class_construction" => "constructor",
                            "scoped_function_name" => "ancestor",
                            "inheritance" => "namespace",
                            "member_access" => "member",
                            "call_other" => "function",
                            "function_pointer"
                                if parent.child_by_field_name("receiver").is_some() =>
                            {
                                "function"
                            }
                            _ => return false,
                        };
                        parent.child_by_field_name(field) == Some(node)
                    });
                    if !special {
                        file.words.push(node.byte_range());
                    }
                }
                "inheritance" | "preproc_include" => file.link(node),
                "function_definition" => file.declare(node, SymbolKind::FUNCTION, false),
                "class_definition" => file.declare(node, SymbolKind::CLASS, false),
                "preproc_def" | "preproc_function_def" => {
                    file.declare(node, SymbolKind::CONSTANT, false)
                }
                "global_var" => file.declare(node, SymbolKind::VARIABLE, false),
                "local_var_decl"
                | "local_var_decl_no_semi"
                | "parameter"
                | "for_init_decl"
                | "for_statement"
                | "foreach_statement" => file.declare(node, SymbolKind::VARIABLE, true),
                _ => {}
            }
        });
        file
    }

    fn declare(&mut self, node: Node<'_>, kind: SymbolKind, local: bool) {
        let visibility = if local {
            let Some(span) = scope(node) else { return };
            Some(span)
        } else {
            None
        };
        let mut cursor = node.walk();
        for name in node.children_by_field_name("name", &mut cursor) {
            if name.is_missing() || name.kind() != "identifier" {
                continue;
            }
            let body = node.child_by_field_name("body");
            let end = match node.kind() {
                "function_definition" => body.map_or(name.end_byte(), |b| b.start_byte()),
                "preproc_def" | "preproc_function_def" | "parameter" => node.end_byte(),
                _ => name.end_byte(),
            };
            let private = node.children(&mut node.walk()).any(|child| {
                child.kind() == "type_modifier" && &self.text[child.byte_range()] == "private"
            });
            let bytes = node.start_byte()..end;
            let mut detail = self.text[bytes]
                .split_whitespace()
                .collect::<Vec<_>>()
                .join(" ");
            if kind == SymbolKind::VARIABLE
                && node.kind() != "parameter"
                && let Some(ty) = node.child_by_field_name("type")
            {
                detail = format!(
                    "{} {}",
                    &self.text[ty.byte_range()],
                    &self.text[name.byte_range()]
                );
            }
            self.symbols.push(Symbol {
                name: name.byte_range(),
                kind,
                detail,
                scope: visibility.clone(),
                private,
                prototype: kind == SymbolKind::FUNCTION && body.is_some_and(|b| b.kind() == ";"),
            });
        }
    }

    fn link(&mut self, node: Node<'_>) {
        let inherit = node.kind() == "inheritance";
        let Some(target) = node.child_by_field_name(if inherit { "source" } else { "path" }) else {
            return;
        };
        let span = target.byte_range();
        let raw = &self.text[span.clone()];
        let system = raw.starts_with('<');
        let path = raw.trim_matches(['"', '<', '>']);
        let path = if target.kind() == "identifier" {
            let Some(value) = self
                .symbols
                .iter()
                .rev()
                .find(|s| s.kind == SymbolKind::CONSTANT && &self.text[s.name.clone()] == path)
                .and_then(|s| s.detail.split('"').nth(1))
            else {
                return;
            };
            value
        } else {
            path
        };
        let namespace = node
            .child_by_field_name("namespace")
            .map(|n| self.text[n.byte_range()].to_owned());
        self.links.push(Link {
            span,
            path: path.to_owned(),
            namespace,
            inherit,
            system,
            resolved: Default::default(),
        });
    }

    pub fn name(&self, s: &Symbol) -> &str {
        &self.text[s.name.clone()]
    }

    pub fn word(&self, at: usize) -> Option<Span> {
        let i = self.words.partition_point(|s| s.end < at);
        self.words.get(i).filter(|s| s.start <= at).cloned()
    }

    pub fn location(&self, span: Span) -> Option<Location> {
        Some(Location::new(
            file_uri(&self.path)?,
            range(&self.text, span),
        ))
    }
}
