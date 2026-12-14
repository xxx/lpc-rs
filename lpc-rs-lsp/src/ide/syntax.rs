use std::{collections::HashMap, ops::Range, path::PathBuf, sync::Arc};

use lpc_rs_core::{
    function_flags::FunctionFlags, global_var_flags::GlobalVarFlags, visibility::Visibility,
};
use lsp_types::{Location, SymbolKind};
use tree_sitter::{Node, Parser, Tree};

use crate::documents::{file_uri, range};

pub type Span = Range<usize>;

pub struct Symbol {
    pub name: Span,
    pub kind: SymbolKind,
    pub detail: String,
    pub docs: Option<Span>,
    pub scope: Option<Span>,
    pub private: bool,
    pub public: bool,
    pub prototype: bool,
    pub native: bool,
    pub conditional: bool,
}

impl Symbol {
    pub fn visible_at(&self, offset: usize) -> bool {
        self.scope
            .as_ref()
            .is_some_and(|scope| scope.contains(&offset))
            && self.name.start <= offset
    }
}

pub struct Member {
    pub receiver: Span,
    pub end: usize,
}

pub struct Link {
    pub end: usize,
    pub restricted: bool,
    pub private: bool,
    pub span: Span,
    pub path: String,
    pub namespace: Option<String>,
    pub inherit: bool,
    pub system: bool,
}

pub struct Source {
    pub path: PathBuf,
    pub text: Arc<str>,
    pub symbols: Box<[Symbol]>,
    pub links: Box<[Link]>,
    pub members: HashMap<usize, Member>,
    pub words: Box<[Span]>,
    pub errors: bool,
}

struct SourceBuilder {
    text: Arc<str>,
    symbols: Vec<Symbol>,
    links: Vec<Link>,
    members: HashMap<usize, Member>,
    words: Vec<Span>,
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
        let mut file = SourceBuilder {
            text,
            symbols: vec![],
            links: vec![],
            members: Default::default(),
            words: vec![],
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
                            "call_other" | "member_access" => {
                                let field = if parent.kind() == "call_other" {
                                    "function"
                                } else {
                                    "member"
                                };
                                if parent.child_by_field_name(field) == Some(node)
                                    && parent
                                        .child_by_field_name("operator")
                                        .is_some_and(|op| op.kind() == "->")
                                    && let Some(receiver) = parent.child_by_field_name("object")
                                {
                                    file.members.insert(
                                        node.start_byte(),
                                        Member {
                                            receiver: receiver.byte_range(),
                                            end: parent.end_byte(),
                                        },
                                    );
                                    return false;
                                }
                                field
                            }
                            "function_pointer"
                                if parent.child_by_field_name("function") == Some(node) =>
                            {
                                if let Some(receiver) = parent.child_by_field_name("receiver") {
                                    file.members.insert(
                                        node.start_byte(),
                                        Member {
                                            receiver: receiver.byte_range(),
                                            end: parent.end_byte(),
                                        },
                                    );
                                }
                                return false;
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
        // A documented prototype can precede an uncommented implementation in the same file.
        let prototypes: HashMap<_, _> = file
            .symbols
            .iter()
            .filter(|s| s.prototype)
            .filter_map(|s| Some((&file.text[s.name.clone()], s.docs.clone()?)))
            .collect();
        if !prototypes.is_empty() {
            for symbol in &mut file.symbols {
                if symbol.kind == SymbolKind::FUNCTION && symbol.docs.is_none() {
                    symbol.docs = prototypes.get(&file.text[symbol.name.clone()]).cloned();
                }
            }
        }
        Self {
            path,
            text: file.text,
            symbols: file.symbols.into_boxed_slice(),
            links: file.links.into_boxed_slice(),
            members: file.members,
            words: file.words.into_boxed_slice(),
            errors: tree.root_node().has_error(),
        }
    }
}

impl SourceBuilder {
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
            let modifiers: Vec<_> = node
                .children(&mut node.walk())
                .filter(|n| n.kind() == "type_modifier")
                .map(|n| &self.text[n.byte_range()])
                .collect();
            let visibility_flag = if kind == SymbolKind::FUNCTION {
                FunctionFlags::from(modifiers.as_slice()).visibility()
            } else {
                GlobalVarFlags::from(modifiers).visibility()
            };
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
            let docs = if kind == SymbolKind::FUNCTION {
                super::docs::attached(node, &self.text, &self.text[name.byte_range()])
            } else {
                None
            };
            self.symbols.push(Symbol {
                docs,
                name: name.byte_range(),
                kind,
                detail,
                scope: visibility.clone(),
                private: visibility_flag == Visibility::Private,
                public: visibility_flag == Visibility::Public,
                conditional: kind == SymbolKind::FUNCTION
                    && node
                        .parent()
                        .is_some_and(|p| p.kind().starts_with("preproc_")),
                native: kind == SymbolKind::FUNCTION && body.is_some_and(|b| b.kind() == "="),
                prototype: kind == SymbolKind::FUNCTION && body.is_some_and(|b| b.kind() == ";"),
            });
        }
    }

    fn link(&mut self, node: Node<'_>) {
        let inherit = node.kind() == "inheritance";
        let Some(target) = node.child_by_field_name(if inherit { "source" } else { "path" }) else {
            return;
        };
        let mut cursor = node.walk();
        let end = if inherit {
            node.children_by_field_name("source", &mut cursor)
                .last()
                .map_or(target.end_byte(), |n| n.end_byte())
        } else {
            target.end_byte()
        };
        let span = target.start_byte()..end;
        let raw = &self.text[span.clone()];
        let system = raw.starts_with('<');
        let path = raw.trim_matches(['"', '<', '>']);
        let path = if end != target.end_byte() || target.kind() == "concatenated_string" {
            ""
        } else if target.kind() == "identifier" {
            self.symbols
                .iter()
                .rev()
                .find(|s| s.kind == SymbolKind::CONSTANT && &self.text[s.name.clone()] == path)
                .and_then(|s| {
                    s.detail
                        .strip_prefix("#define ")?
                        .strip_prefix(path)?
                        .strip_prefix(' ')?
                        .trim_matches(['(', ')'])
                        .strip_prefix('"')?
                        .strip_suffix('"')
                })
                .filter(|value| !value.contains('"'))
                .unwrap_or("")
        } else {
            path
        };
        let namespace = node
            .child_by_field_name("namespace")
            .map(|n| self.text[n.byte_range()].to_owned());
        self.links.push(Link {
            end: node.end_byte(),
            private: node
                .children(&mut node.walk())
                .any(|n| &self.text[n.byte_range()] == "private"),
            restricted: node
                .children(&mut node.walk())
                .any(|n| matches!(&self.text[n.byte_range()], "private" | "protected")),
            span,
            path: path.to_owned(),
            namespace,
            inherit,
            system,
        });
    }
}

impl Source {
    // Mudlibs may keep a native stub and an LPC implementation in separate branches.
    pub fn method_definitions(&self) -> impl Iterator<Item = &Symbol> {
        self.symbols
            .iter()
            .filter(|s| !s.native)
            .chain(self.symbols.iter().filter(|s| s.native))
            .filter(|s| s.kind == SymbolKind::FUNCTION && !s.prototype)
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
