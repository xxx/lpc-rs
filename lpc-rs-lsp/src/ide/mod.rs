pub(crate) mod analysis;
mod definition;
mod docs;
mod format;
mod index;
mod receiver;
mod rename;
mod syntax;

use crate::{
    documents::{byte_offset, file_path, file_uri, range},
    efuns,
};
pub use index::Index;
pub(crate) use index::include_candidates;
use lpc_rs::compiler::lexer::{LexWrapper, Token};
use lpc_rs_errors::span::HasSpan;
use lsp_server::{ErrorCode, Request, Response};
use lsp_types::{
    CompletionItem, CompletionItemKind, CompletionTextEdit, DocumentFormattingParams,
    DocumentRangeFormattingParams, Documentation, Location, MarkupContent, Position, Range,
    SymbolKind, TextDocumentPositionParams, TextEdit, Uri,
};
use serde_json::{Value, json};
use std::collections::HashSet;
use syntax::{Source, Span, Symbol};

type Binding<'a> = (&'a Source, &'a Symbol);

fn find<'a>(visible: &[Binding<'a>], name: &str) -> Option<Binding<'a>> {
    visible
        .iter()
        .copied()
        .find(|(file, s)| file.name(s) == name)
}

fn matches_binding(a: Binding<'_>, b: Binding<'_>) -> bool {
    a.0.path == b.0.path && a.1.name == b.1.name
}

fn valid_name(name: &str) -> bool {
    let mut tokens = LexWrapper::new(name, 0);
    matches!(tokens.next(),Some(Ok(Token::Id(t))) if t.1==name) && tokens.next().is_none()
}

fn signature_site(text: &str, byte: usize) -> Option<(Span, u32)> {
    let mut stack = Vec::new();
    let mut previous = None;
    for token in LexWrapper::new(text, 0).flatten() {
        let span = token.span();
        if span.l() >= byte {
            break;
        }
        match token {
            Token::LParen(_) => stack.push((previous.take(), 0)),
            Token::LBrace(_) | Token::LBracket(_) => stack.push((None, 0)),
            Token::RParen(_) | Token::RBracket(_) | Token::RBrace(_) => {
                stack.pop();
            }
            Token::Comma(_) => {
                if let Some((_, n)) = stack.last_mut() {
                    *n += 1;
                }
            }
            _ => {}
        }
        previous = matches!(token, Token::Id(_)).then_some(span.l()..span.r());
    }
    stack
        .into_iter()
        .rev()
        .find_map(|(name, n)| Some((name?, n)))
}

fn signature_help(label: String, active: u32, docs: Option<MarkupContent>) -> Value {
    let mut parameters = Vec::new();
    let mut depth = 0usize;
    let mut start = 0;
    for token in LexWrapper::new(&label, 0).flatten() {
        let span = token.span();
        if depth == 1 && matches!(token, Token::Comma(_) | Token::RParen(_)) {
            let param = label[start..span.l()].trim();
            if !param.is_empty() {
                parameters.push(json!({"label":param}));
            }
            start = span.r();
        }
        match token {
            Token::LParen(_) | Token::LBrace(_) | Token::LBracket(_) => {
                if depth == 0 {
                    start = span.r();
                }
                depth += 1;
            }
            Token::RParen(_) | Token::RBrace(_) | Token::RBracket(_) => {
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    break;
                }
            }
            _ => {}
        }
    }
    let active = active.min(parameters.len().saturating_sub(1) as u32);
    let mut signature = json!({"label":label,"parameters":parameters});
    if let Some(docs) = docs {
        signature["documentation"] = json!(docs);
    }
    json!({"signatures":[signature],"activeSignature":0,"activeParameter":active})
}

fn suggestions(
    source: &Source,
    word: Span,
    at: Position,
    byte: usize,
    visible: &[Binding<'_>],
) -> Value {
    let prefix = &source.text[word.start..byte];
    let mut names = HashSet::new();
    let mut items = Vec::new();
    let edit_range = range(&source.text, word);
    for &(file, symbol) in visible {
        let name = file.name(symbol);
        if !name.starts_with(prefix) || !names.insert(name) {
            continue;
        }
        let kind = match symbol.kind {
            SymbolKind::FUNCTION => CompletionItemKind::FUNCTION,
            SymbolKind::CLASS => CompletionItemKind::CLASS,
            SymbolKind::CONSTANT => CompletionItemKind::CONSTANT,
            _ => CompletionItemKind::VARIABLE,
        };
        items.push(CompletionItem {
            label: name.into(),
            kind: Some(kind),
            detail: Some(symbol.detail.clone()),
            documentation: file.documentation(symbol).map(Documentation::MarkupContent),
            text_edit: Some(CompletionTextEdit::Edit(TextEdit::new(
                edit_range,
                name.into(),
            ))),
            ..Default::default()
        });
    }
    items.extend(
        efuns::complete(&source.text, at)
            .into_iter()
            .filter(|c| !names.contains(c.label.as_str())),
    );
    json!(items)
}

fn symbols<'a>(files: impl Iterator<Item = &'a Source>, query: &str, limit: usize) -> Value {
    let query = query.to_lowercase();
    let mut results = Vec::new();
    for file in files {
        for symbol in &file.symbols {
            let name = file.name(symbol);
            if symbol.scope.is_some() || symbol.prototype || !name.to_lowercase().contains(&query) {
                continue;
            }
            results.push(json!({"name":name,"kind":symbol.kind,"location":file.location(symbol.name.clone())}));
            if results.len() == limit {
                return Value::Array(results);
            }
        }
    }
    Value::Array(results)
}

impl Index {
    pub async fn request(&mut self, request: Request) -> Response {
        let method = request.method.as_str();
        let result = self.dispatch(method, request.params).await;
        match result {
            Ok(value) => Response::new_ok(request.id, value),
            Err(message) if message == "unsupported" => Response::new_err(
                request.id,
                ErrorCode::MethodNotFound as i32,
                format!("Unsupported method: {method}"),
            ),
            Err(message) => Response::new_err(request.id, ErrorCode::InvalidParams as i32, message),
        }
    }

    async fn dispatch(&mut self, method: &str, params: Value) -> Result<Value, String> {
        if method == "workspace/symbol" {
            let files = self.files.read();
            let query = params["query"].as_str().ok_or("Missing symbol query")?;
            return Ok(symbols(files.values().map(|s| s.as_ref()), query, 256));
        }
        if !matches!(
            method,
            "textDocument/definition"
                | "textDocument/references"
                | "textDocument/documentHighlight"
                | "textDocument/documentSymbol"
                | "textDocument/hover"
                | "textDocument/completion"
                | "textDocument/prepareRename"
                | "textDocument/rename"
                | "textDocument/signatureHelp"
                | "textDocument/formatting"
                | "textDocument/rangeFormatting"
        ) {
            return Err("unsupported".into());
        }
        let uri: Uri = serde_json::from_value(params["textDocument"]["uri"].clone())
            .map_err(|e| e.to_string())?;
        let Some(current) = file_path(&uri).and_then(|path| self.files.read().get(&path).cloned())
        else {
            return Ok(Value::Null);
        };
        let source = &current;
        match method {
            "textDocument/documentSymbol" => {
                return Ok(symbols(std::iter::once(source.as_ref()), "", usize::MAX));
            }
            "textDocument/formatting" => {
                let p: DocumentFormattingParams =
                    serde_json::from_value(params).map_err(|e| e.to_string())?;
                return Ok(json!(format::format(&source.text, &p.options, None)));
            }
            "textDocument/rangeFormatting" => {
                let p: DocumentRangeFormattingParams =
                    serde_json::from_value(params).map_err(|e| e.to_string())?;
                return Ok(json!(format::format(
                    &source.text,
                    &p.options,
                    Some(p.range)
                )));
            }
            _ => {}
        }
        let at: TextDocumentPositionParams =
            serde_json::from_value(params.clone()).map_err(|e| e.to_string())?;
        let Some(byte) = byte_offset(&source.text, at.position) else {
            return Ok(Value::Null);
        };
        if method == "textDocument/definition" {
            return Ok(json!(self.definition(source, byte).await));
        }
        if method == "textDocument/signatureHelp" {
            let Some((word, n)) = signature_site(&source.text, byte) else {
                return Ok(Value::Null);
            };
            self.prepare_receiver(&source.path, &word);
            let files = self.files.read();
            let visible = self.visible(&files, source, &word);
            let name = &source.text[word.clone()];
            let signature = if let Some((file, s)) = find(&visible, name) {
                (s.kind == SymbolKind::FUNCTION)
                    .then(|| signature_help(s.detail.clone(), n, file.documentation(s)))
            } else {
                efuns::signature(&source.text, word.start)
                    .map(|label| signature_help(label, n, Some(efuns::help(name))))
            };
            return Ok(signature.unwrap_or(Value::Null));
        }
        let word = source.word(byte).or_else(|| {
            (method == "textDocument/completion"
                && (source.text[..byte].ends_with("->")
                    || efuns::namespace(&source.text, byte).is_some()))
            .then_some(byte..byte)
        });
        let Some(word) = word else {
            return Ok(match method {
                "textDocument/completion" => json!(efuns::complete(&source.text, at.position)),
                "textDocument/hover" => json!(efuns::hover(&source.text, at.position)),
                _ => Value::Null,
            });
        };
        let receiver = self.prepare_receiver(&source.path, &word);
        let files = self.files.read();
        let visible = self.visible(&files, source, &word);
        if method == "textDocument/completion" {
            return Ok(suggestions(source, word, at.position, byte, &visible));
        }
        let name = &source.text[word.clone()];
        let Some(target) = find(&visible, name) else {
            return Ok(if method == "textDocument/hover" {
                json!(efuns::hover(&source.text, at.position))
            } else {
                Value::Null
            });
        };
        let (owner, symbol) = target;
        match method {
            "textDocument/hover" => {
                let path = owner.path.strip_prefix(&self.root).unwrap_or(&owner.path);
                let mut value = format!("~~~lpc\n{}\n~~~", symbol.detail);
                if let Some(docs) = owner.documentation(symbol) {
                    value.push_str("\n\n");
                    value.push_str(&docs.value);
                }
                value.push_str(&format!("\n\n`{}`", path.display()));
                if let Some(receiver::Receiver::Hint(path)) = receiver {
                    let relative = path.strip_prefix(&self.root).unwrap_or(&path);
                    value.push_str(&format!(
                        "\n\nUsing the configured receiver hint `/{}`.",
                        relative.display()
                    ));
                }
                Ok(
                    json!({"range":range(&source.text,word),"contents":{"kind":"markdown","value":value}}),
                )
            }
            "textDocument/prepareRename" | "textDocument/rename" => {
                if matches!(receiver, Some(receiver::Receiver::Hint(_))) {
                    return if method == "textDocument/prepareRename" {
                        Ok(Value::Null)
                    } else {
                        Err("A configured receiver hint cannot establish a rename target".into())
                    };
                }
                if symbol.scope.is_none() {
                    if method == "textDocument/prepareRename" {
                        return Ok(if self.check_renameable(&files, target).is_ok() {
                            json!(range(&source.text, word))
                        } else {
                            Value::Null
                        });
                    }
                    return self.rename_project(
                        &files,
                        target,
                        params["newName"].as_str().ok_or("Missing new name")?,
                    );
                }
                if source.errors || source.path != owner.path {
                    return if method == "textDocument/prepareRename" {
                        Ok(Value::Null)
                    } else {
                        Err("Rename requires a local variable or parameter in a complete syntax tree".into())
                    };
                }

                let contexts = self.textual_sources(&files, source);
                if contexts
                    .iter()
                    .any(|file| rename::macro_mentions(&file.text, name))
                {
                    return if method == "textDocument/prepareRename" {
                        Ok(Value::Null)
                    } else {
                        Err(format!(
                            "A macro may refer to {name} in this compilation unit"
                        ))
                    };
                }
                if method == "textDocument/prepareRename" {
                    return Ok(json!(range(&source.text, word)));
                }
                let new = params["newName"].as_str().ok_or("Missing new name")?;
                if !valid_name(new)
                    || contexts
                        .iter()
                        .any(|file| rename::macro_mentions(&file.text, new))
                    || source.words.iter().any(|w| &source.text[w.clone()] == new)
                    || find(&visible, new).is_some()
                {
                    return Err("Choose an unused, valid LPC identifier".into());
                }
                let changes: Vec<_> = self
                    .occurrences(&files, source, target, true)
                    .into_iter()
                    .map(|r| TextEdit::new(r, new.into()))
                    .collect();
                Ok(json!({"changes":{(uri.as_str()):changes}}))
            }
            "textDocument/documentHighlight" => Ok(Value::Array(
                self.occurrences(&files, source, target, true)
                    .into_iter()
                    .map(|r| json!({"range":r}))
                    .collect(),
            )),
            "textDocument/references" => {
                let include = params["context"]["includeDeclaration"]
                    .as_bool()
                    .unwrap_or(false);
                let mut locations = vec![];
                for file in files.values() {
                    if (symbol.scope.is_some() || symbol.private) && file.path != owner.path {
                        continue;
                    }
                    if file.text.contains(name)
                        && let Some(uri) = file_uri(&file.path)
                    {
                        locations.extend(
                            self.occurrences(&files, file, target, include)
                                .into_iter()
                                .map(|r| Location::new(uri.clone(), r)),
                        );
                    }
                }
                Ok(json!(locations))
            }
            _ => Err("unsupported".into()),
        }
    }
    fn occurrences(
        &self,
        files: &index::Files,
        file: &Source,
        target: Binding<'_>,
        include: bool,
    ) -> Vec<Range> {
        let name = target.0.name(target.1);
        let mut global = None;
        let mut ranges = Vec::new();
        for word in &file.words {
            if &file.text[word.clone()] != name
                || (!include && file.path == target.0.path && *word == target.1.name)
            {
                continue;
            }
            let before = file.text[..word.start].trim_end();
            if before.ends_with('.') {
                continue;
            }
            let binding = if before.ends_with("::")
                || before.ends_with("->")
                || file.members.contains_key(&word.start)
            {
                find(&self.visible(files, file, word), name)
            } else if let Some(local) = file
                .symbols
                .iter()
                .filter(|s| s.visible_at(word.start) && file.name(s) == name)
                .max_by_key(|s| s.name.start)
            {
                Some((file, local))
            } else if target.1.scope.is_none() {
                *global.get_or_insert_with(|| find(&self.visible(files, file, &(0..0)), name))
            } else {
                None
            };
            if binding.is_some_and(|s| matches_binding(s, target)) {
                ranges.push(range(&file.text, word.clone()));
            }
        }
        ranges
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::documents::{Document, Documents, position};
    use lpc_rs_utils::config::ConfigBuilder;
    use std::fs;

    mod resolution;

    fn block_on<T>(future: impl Future<Output = T>) -> T {
        tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap()
            .block_on(future)
    }

    impl Index {
        fn run(&mut self, method: &str, params: Value) -> Result<Value, String> {
            block_on(self.dispatch(method, params))
        }
    }

    struct Project {
        dir: tempfile::TempDir,
        index: Index,
        docs: Documents,
    }
    impl Project {
        fn new() -> Self {
            let dir = tempfile::tempdir().unwrap();
            let config = ConfigBuilder::default()
                .lib_dir(dir.path().to_string_lossy())
                .build()
                .unwrap();
            Self {
                index: Index::new(config.into()),
                dir,
                docs: Documents::default(),
            }
        }
        fn open(&mut self, path: &str, text: &str) -> Uri {
            let path = self.dir.path().join(path);
            let uri = file_uri(&path).unwrap();
            let version = self.docs.get(&uri).map_or(1, |d| d.version + 1);
            self.docs.insert(
                uri.clone(),
                Document {
                    path,
                    version,
                    text: text.into(),
                },
            );
            self.index.sync(&self.docs);
            uri
        }
        fn params(&self, uri: &Uri, marker: &str) -> Value {
            let text = &self.docs[uri].text;
            let at = position(text, text.rfind(marker).unwrap());
            json!({"textDocument":{"uri":uri},"position":at})
        }
    }

    #[test]
    fn navigation_observes_inherits_includes_and_unsaved_edits() {
        let mut p = Project::new();
        fs::write(
            p.dir.path().join("base.c"),
            "int inherited(int count) { return count; }",
        )
        .unwrap();
        fs::write(p.dir.path().join("defs.h"), "#define LIMIT 5\n").unwrap();
        let uri=p.open("child.c","inherit \"/base\" parent;\n#include \"defs.h\"\nint go(){ return parent::inherited(LIMIT); }");
        let at = p.params(&uri, "inherited");
        let target = p.index.run("textDocument/definition", at.clone()).unwrap();
        assert!(target["uri"].as_str().unwrap().ends_with("/base.c"));
        let at_header = p.params(&uri, "defs.h");
        assert!(
            p.index.run("textDocument/definition", at_header).unwrap()["uri"]
                .as_str()
                .unwrap()
                .ends_with("/defs.h")
        );
        assert!(
            p.index
                .run("textDocument/hover", p.params(&uri, "LIMIT"))
                .unwrap()
                .to_string()
                .contains("#define LIMIT 5")
        );
        let base = p.open("base.c", "\nint inherited(int changed) {return changed;}");
        assert_eq!(
            p.index.run("textDocument/definition", at.clone()).unwrap()["range"]["start"]["line"],
            1
        );
        assert!(
            p.index
                .run("textDocument/hover", at.clone())
                .unwrap()
                .to_string()
                .contains("changed")
        );
        let refs = p.index.run("textDocument/references", at.clone()).unwrap();
        assert_eq!(refs.as_array().unwrap().len(), 1);
        assert_eq!(refs[0]["uri"], json!(uri));
        p.docs.remove(&base);
        p.index.sync(&p.docs);
        assert_eq!(
            p.index.run("textDocument/definition", at).unwrap()["range"]["start"]["line"],
            0
        );
    }

    #[test]
    fn rename_respects_scopes_comments_strings_and_member_names() {
        let mut p = Project::new();
        let uri = p.open(
            "test.c",
            r#"int f(int n) {
            string label="🌱 n"; // n
            {int n=1; write(n);}
            ob->n(n);
            return n;
        }"#,
        );
        let mut at = p.params(&uri, "n;");
        at["newName"] = json!("count");
        let edit = p.index.run("textDocument/rename", at.clone()).unwrap();
        let changes = edit["changes"][uri.as_str()].as_array().unwrap();
        assert_eq!(
            changes
                .iter()
                .map(|c| c["range"]["start"]["line"].as_u64().unwrap())
                .collect::<Vec<_>>(),
            vec![0, 3, 4]
        );
        for bad in ["int", "n n", "label", "f", ""] {
            at["newName"] = json!(bad);
            assert!(p.index.run("textDocument/rename", at.clone()).is_err());
        }
        assert_eq!(
            p.index
                .run("textDocument/prepareRename", p.params(&uri, "f("))
                .unwrap(),
            Value::Null
        );
    }

    #[test]
    fn completion_and_hover_prefer_the_nearest_declaration() {
        let mut p = Project::new();
        let uri=p.open("test.c","int write(int n) {return n;}\nint go(int input) { int total = input; return write(total); }");
        let at = p.params(&uri, "write(");
        let hover = p.index.run("textDocument/hover", at.clone()).unwrap();
        assert!(hover.to_string().contains("int write(int n)"));
        let mut prefix = at;
        prefix["position"]["character"] =
            json!(prefix["position"]["character"].as_u64().unwrap() + 3);
        let items = p.index.run("textDocument/completion", prefix).unwrap();
        assert_eq!(
            items
                .as_array()
                .unwrap()
                .iter()
                .filter(|v| v["label"] == "write")
                .count(),
            1
        );
        let at = p.params(&uri, "total)");
        assert!(
            p.index
                .run("textDocument/completion", at)
                .unwrap()
                .as_array()
                .unwrap()
                .iter()
                .any(|v| v["label"] == "input")
        );
        let explicit = p.open(
            "other.c",
            "int write(int n){return n;} void f(){efun::write(1);}",
        );
        assert!(
            p.index
                .run("textDocument/hover", p.params(&explicit, "write(1"))
                .unwrap()
                .to_string()
                .contains("Built-in efun")
        );
    }

    #[test]
    fn signature_help_handles_nested_defaults() {
        let help = signature_help("mixed run(string s, int *xs = ({1, 2}))".into(), 1, None);
        assert_eq!(help["activeParameter"], 1);
        assert_eq!(
            help["signatures"][0]["parameters"][1]["label"],
            "int *xs = ({1, 2})"
        );
    }

    #[test]
    fn private_globals_and_dynamic_members_stay_out_of_other_objects() {
        let mut p = Project::new();
        p.open(
            "parent.c",
            "private int hidden; private int secret() {return hidden;}",
        );
        let uri = p.open(
            "child.c",
            "inherit \"/parent\"; int run(int n){ob->n(); return hidden;}",
        );
        assert_eq!(
            p.index
                .run("textDocument/definition", p.params(&uri, "hidden"))
                .unwrap(),
            Value::Null
        );
        assert_eq!(
            p.index
                .run("textDocument/definition", p.params(&uri, "n()"))
                .unwrap(),
            Value::Null
        );
    }

    #[test]
    fn nested_calls_count_only_outer_arguments() {
        let src = "void foo(){ run(g(1,2), ({3,4}), ";
        let (span, n) = signature_site(src, src.len()).unwrap();
        assert_eq!((&src[span], n), ("run", 2));
    }

    #[test]
    fn workspace_and_document_symbols_do_not_leak_locals() {
        let mut p = Project::new();
        let uri = p.open(
            "a.c",
            "private int number; int get(){int local=0; return number;}",
        );
        let symbols = p
            .index
            .run(
                "textDocument/documentSymbol",
                json!({"textDocument":{"uri":uri}}),
            )
            .unwrap();
        assert_eq!(symbols.as_array().unwrap().len(), 2);
        let matching = p
            .index
            .run("workspace/symbol", json!({"query":"GET"}))
            .unwrap();
        assert_eq!(matching[0]["name"], "get");
    }

    #[test]
    fn member_navigation_resolves_headers_and_only_public_methods() {
        let mut p = Project::new();
        fs::write(
            p.dir.path().join("defs.h"),
            "#define SERVICE (\"/server\")\n",
        )
        .unwrap();
        fs::write(p.dir.path().join("server.c"),"inherit \"/base\"; private int hidden(){return 0;} protected void secret(){} static int internal(){return 1;} int read(int n){ return n; }").unwrap();
        fs::write(p.dir.path().join("base.c"), "void inherited(){}").unwrap();
        let uri=p.open("test.c","#include \"defs.h\"\nvoid f(){ SERVICE->read(1); \"/server\"->inherited(); SERVICE->hidden(); }");
        let at = p.params(&uri, "read(");
        let location = p.index.run("textDocument/definition", at.clone()).unwrap();
        assert!(location["uri"].as_str().unwrap().ends_with("server.c"));
        assert!(
            p.index
                .run("textDocument/hover", at.clone())
                .unwrap()
                .to_string()
                .contains("int read(int n)")
        );
        let items = p.index.run("textDocument/completion", at.clone()).unwrap();
        let labels: Vec<_> = items
            .as_array()
            .unwrap()
            .iter()
            .map(|v| v["label"].as_str().unwrap())
            .collect();
        assert_eq!(labels, ["read", "inherited"]);
        let refs = p.index.run("textDocument/references", at).unwrap();
        assert_eq!(refs.as_array().unwrap().len(), 1);
        assert!(
            p.index
                .run("textDocument/definition", p.params(&uri, "hidden()"))
                .unwrap()
                .is_null()
        );
        assert!(
            p.index
                .run("textDocument/definition", p.params(&uri, "inherited()"))
                .unwrap()["uri"]
                .as_str()
                .unwrap()
                .ends_with("/base.c")
        );
        let uri = p.open("test.c", "#include \"defs.h\"\nvoid f(){ SERVICE->");
        let at = json!({"textDocument":{"uri":uri},"position":position(&p.docs[&uri].text,p.docs[&uri].text.len())});
        assert!(
            p.index
                .run("textDocument/completion", at)
                .unwrap()
                .to_string()
                .contains("inherited")
        );
    }

    #[test]
    fn compiler_paths_follow_macro_expansion_until_the_document_changes() {
        use crate::check::{Check, check_with_analysis};
        let mut p = Project::new();
        let config = ConfigBuilder::default()
            .lib_dir(p.dir.path().to_string_lossy())
            .build()
            .unwrap();
        fs::write(p.dir.path().join("parent.c"), "int value(){return 42;}").unwrap();
        fs::write(p.dir.path().join("other.c"), "int value(){return 9;}").unwrap();
        let uri = p.open(
            "child.c",
            r#"#define ROOT "/"
inherit ROOT + "parent" parent;
int go() { return parent::value() + (ROOT + "other")->value(); }
"#,
        );
        let job = Check {
            generation: 1,
            documents: p.docs.clone(),
        };
        let (reports, analysis) =
            block_on(check_with_analysis(&job, config.into(), Default::default()));
        assert!(reports[&uri].is_empty(), "{reports:?}");
        p.index.apply_analysis(analysis);
        let target = p
            .index
            .run(
                "textDocument/definition",
                p.params(&uri, "ROOT + \"parent\""),
            )
            .unwrap();
        assert!(
            target["uri"]
                .as_str()
                .is_some_and(|s| s.ends_with("parent.c")),
            "{target}"
        );
        let at = p.params(&uri, "value();");
        let remote = p.index.run("textDocument/definition", at.clone()).unwrap();
        assert!(
            remote["uri"]
                .as_str()
                .is_some_and(|s| s.ends_with("other.c")),
            "{remote}"
        );
        p.open("child.c", &p.docs[&uri].text.replace("other", "moved"));
        let choices = p.index.run("textDocument/definition", at.clone()).unwrap();
        assert!(choices.is_array(), "{choices}");
        assert!(p.index.run("textDocument/hover", at).unwrap().is_null());
    }

    #[test]
    fn rename_builds_a_workspace_edit_for_inherited_and_remote_calls() {
        let mut p = Project::new();
        let owner = p.open("server.c", "int query_total(int n){ return n+1; }");
        let child = p.open(
            "child.c",
            "inherit \"/server\" api; int inherited(){ return api::query_total(2); }",
        );
        let remote = p.open("client.c", "int go(){return \"/server\"->query_total(2);}");
        let mut at = p.params(&child, "query_total");
        at["newName"] = json!("query_amount");
        assert!(p.index.run("textDocument/rename", at.clone()).is_err());
        p.index
            .scanned
            .store(true, std::sync::atomic::Ordering::Release);
        let edit = p.index.run("textDocument/rename", at.clone()).unwrap();
        for uri in [owner, child, remote] {
            let edits = edit["changes"][uri.as_str()].as_array().unwrap();
            assert_eq!(edits.len(), 1);
            assert_eq!(edits[0]["newText"], "query_amount");
        }
        p.open("other.c", "int x(object obj){return obj->query_total(3);}");
        assert!(p.index.run("textDocument/rename", at.clone()).is_err());
        p.open("other.c", "void cb(){call_out(\"query_total\",1);}");
        assert!(p.index.run("textDocument/rename", at.clone()).is_err());
        p.open("other.c", "#define READ query_total\n");
        assert!(p.index.run("textDocument/rename", at).is_err());
    }

    #[test]
    fn rename_private_symbols_detects_conflicts_and_preserves_comments() {
        let mut p = Project::new();
        let uri=p.open("private.c","private int stored_value; // stored_value\nprivate int get_value() { return stored_value; }");
        let mut at = p.params(&uri, "stored_value;");
        at["newName"] = json!("stored_count");
        assert!(p.index.run("textDocument/rename", at.clone()).is_err());
        p.index
            .scanned
            .store(true, std::sync::atomic::Ordering::Release);
        let edit = p.index.run("textDocument/rename", at.clone()).unwrap();
        assert_eq!(edit["changes"][uri.as_str()].as_array().unwrap().len(), 2);
        at["newName"] = json!("get_value");
        assert!(p.index.run("textDocument/rename", at).is_err());
    }

    #[test]
    fn private_inheritance_is_not_reexported() {
        let mut p = Project::new();
        p.open("base.c", "int ancestor(){return 2;}");
        p.open("mid.c", "private inherit \"/base\";");
        let uri = p.open(
            "grandchild.c",
            "inherit \"/mid\"; int go(){return ancestor();}",
        );
        assert!(
            p.index
                .run("textDocument/definition", p.params(&uri, "ancestor"))
                .unwrap()
                .is_null()
        );
    }
    #[test]
    fn workspace_rename_refuses_stale_disk_sources_and_driver_hooks() {
        let mut p = Project::new();
        let base = p.dir.path().join("base.c");
        fs::write(&base, "int original(){return 1;}").unwrap();
        let child = p.open("child.c", "inherit \"/base\"; void create(){original();}");
        p.index
            .scanned
            .store(true, std::sync::atomic::Ordering::Release);
        let mut at = p.params(&child, "original");
        at["newName"] = json!("valid_read");
        assert!(p.index.run("textDocument/rename", at.clone()).is_err());
        at["newName"] = json!("replacement");
        assert!(p.index.run("textDocument/rename", at.clone()).is_ok());
        fs::write(&base, "int inserted; int original(){return 1;}").unwrap();
        assert!(
            p.index
                .run("textDocument/rename", at)
                .unwrap_err()
                .contains("changed outside")
        );
        assert_eq!(
            p.index
                .run("textDocument/prepareRename", p.params(&child, "create"))
                .unwrap(),
            Value::Null
        );
    }

    #[test]
    fn object_receivers_and_bound_pointers_resolve_the_same_public_symbol() {
        let mut p = Project::new();
        let uri = p.open(
            "local.c",
            r#"int test_method(){return 1;}
function bound(){return &("/local")->test_method();}
int f(){return this_object()->test_method();}"#,
        );
        let mut at = p.params(&uri, "test_method();");
        at["context"] = json!({"includeDeclaration":true});
        let refs = p.index.run("textDocument/references", at).unwrap();
        assert_eq!(refs.as_array().unwrap().len(), 3, "{refs}");
    }

    #[test]
    fn hints_follow_inheritance_and_keep_guesses_out_of_rename() {
        let mut p = Project::new();
        let path = p.dir.path().join("base.c");
        fs::write(
            &path,
            "int points(int bonus){return bonus;} protected void hidden(){}",
        )
        .unwrap();
        fs::write(
            p.dir.path().join("living.c"),
            "inherit \"/base\"; void talk(){}",
        )
        .unwrap();
        let client = p.open("client.c", "void f(){ this_player()->points(5); }");
        let mut at = p.params(&client, "points");
        assert!(
            p.index
                .run("textDocument/definition", at.clone())
                .unwrap()
                .is_null()
        );
        p.index
            .configure_receivers(&json!({"receiver_types":{"this_player":"/living"}}));
        let definition = p.index.run("textDocument/definition", at.clone()).unwrap();
        assert_eq!(definition["uri"], json!(file_uri(&path)));
        let hover = p.index.run("textDocument/hover", at.clone()).unwrap();
        assert!(
            hover["contents"]["value"]
                .as_str()
                .unwrap()
                .contains("receiver hint `/living.c`")
        );
        let signature = p
            .index
            .run("textDocument/signatureHelp", p.params(&client, "5)"))
            .unwrap();
        assert_eq!(
            signature["signatures"][0]["parameters"][0]["label"],
            "int bonus"
        );
        let refs = p.index.run("textDocument/references", at.clone()).unwrap();
        assert_eq!(refs[0]["uri"], json!(client));
        p.index
            .scanned
            .store(true, std::sync::atomic::Ordering::Release);
        at["newName"] = json!("score");
        assert!(
            p.index
                .run("textDocument/prepareRename", at.clone())
                .unwrap()
                .is_null()
        );
        assert!(p.index.run("textDocument/rename", at.clone()).is_err());
        let base = p.open("base.c", &fs::read_to_string(&path).unwrap());
        let mut declaration = p.params(&base, "points");
        declaration["newName"] = json!("score");
        assert!(
            p.index
                .run("textDocument/rename", declaration)
                .unwrap_err()
                .contains("receiver hint")
        );
        p.index.configure_receivers(&json!({"receiver_types":{}}));
        let choices = p.index.run("textDocument/definition", at.clone()).unwrap();
        assert!(choices.is_array(), "{choices}");
        assert!(p.index.run("textDocument/hover", at).unwrap().is_null());
    }

    #[test]
    fn complete_after_arrow_handles_aliases_nested_calls_and_partial_names() {
        let mut p = Project::new();
        fs::write(
            p.dir.path().join("player.c"),
            "void play(){} private void hidden(){}",
        )
        .unwrap();
        fs::write(
            p.dir.path().join("container.c"),
            "int capacity(){return 1;}",
        )
        .unwrap();
        p.index.configure_receivers(&json!({"receiver_types":{
            "this_player":"/player", "this_interactive":"/player.c","environment":"/container"
        }}));
        for (receiver, expected) in [
            ("this_player()->", "play"),
            ("this_player ( )->pl", "play"),
            ("TP->", "play"),
            ("TI->pl", "play"),
            ("efun::this_player()->", "play"),
            ("environment(this_player())->", "capacity"),
            ("ENV(TP)->ca", "capacity"),
            ("environment(foo(\")\"))->", "capacity"),
        ] {
            let text = format!(
                "#define TP this_player()\n#define TI (this_interactive())\n#define ENV environment\nvoid f(){{ {receiver}"
            );
            let uri = p.open("file.c", &text);
            let at = json!({"textDocument":{"uri":uri},"position":position(&text,text.len())});
            let result = p.index.run("textDocument/completion", at).unwrap();
            let names: Vec<_> = result
                .as_array()
                .unwrap()
                .iter()
                .map(|item| item["label"].as_str().unwrap())
                .collect();
            assert_eq!(names, [expected], "{receiver}");
        }
    }

    #[test]
    fn hints_ignore_missing_and_escaping_paths_and_do_not_override_local_calls() {
        let mut p = Project::new();
        fs::write(p.dir.path().join("living.c"), "int points(){return 1;}").unwrap();
        p.index.configure_receivers(&json!({"receiver_types":{
            "this_player":"/living","other":"/../living","missing":"/nothing",
            "bad name":"/living","relative":"living","bad":true,"this_object":"/living"
        }}));
        assert_eq!(p.index.receiver_types.len(), 1);
        for expr in [
            "this_player()",
            "other->this_player()",
            "parent::this_player()",
            "this_player",
            "unknown()",
            "this_object()",
        ] {
            let text =
                format!("object this_player(){{return nil;}} void f(){{ {expr}->points(); }}");
            let uri = p.open("test.c", &text);
            let result = p
                .index
                .run("textDocument/definition", p.params(&uri, "points"))
                .unwrap();
            if expr == "this_object()" {
                assert!(result.is_null(), "{expr} {result}");
            } else {
                assert!(result.is_array(), "{expr} {result}");
            }
            assert!(
                p.index
                    .run("textDocument/hover", p.params(&uri, "points"))
                    .unwrap()
                    .is_null()
            );
        }
        let uri = p.open(
            "test.c",
            "object this_player(){return nil;} void f(){efun::this_player()->points();}",
        );
        let definite = p
            .index
            .run("textDocument/definition", p.params(&uri, "points"))
            .unwrap();
        assert!(definite["uri"].as_str().unwrap().ends_with("/living.c"));
    }

    #[test]
    fn prefer_an_lpc_implementation_over_a_conditional_native_stub() {
        let mut p = Project::new();
        fs::write(
            p.dir.path().join("object.c"),
            "#ifdef CFUN\nint count() = \"count\";\n#else\nint count(){return 1;}\n#endif\n",
        )
        .unwrap();
        p.index
            .configure_receivers(&json!({"receiver_types":{"this_player":"/object"}}));
        let uri = p.open("child.c", "int f(){ return this_player()->count(); }");
        let location = p
            .index
            .run("textDocument/definition", p.params(&uri, "count"))
            .unwrap();
        assert_eq!(location["range"]["start"]["line"], 3);
    }

    #[test]
    fn popups_show_the_resolved_functions_docs_and_track_unsaved_changes() {
        let mut p = Project::new();
        fs::write(
            p.dir.path().join("base.c"),
            r#"/*
 * Function name: score
 * Description  : Compute the player's score.
 * Arguments:     bonus: Extra points.
 * Returns:       The final score.
 */
int score(int bonus){return bonus;}"#,
        )
        .unwrap();
        let uri = p.open("file.c", "inherit \"/base\"; int go(){return score(42);}");
        let at = p.params(&uri, "score");
        let hover = p.index.run("textDocument/hover", at.clone()).unwrap();
        let value = hover["contents"]["value"].as_str().unwrap();
        assert!(value.contains("int score(int bonus)"));
        assert!(value.contains("bonus: Extra points."));
        assert!(value.contains("The final score."));
        assert!(!value.contains("Function name"));
        let items = p.index.run("textDocument/completion", at.clone()).unwrap();
        let score = items
            .as_array()
            .unwrap()
            .iter()
            .find(|item| item["label"] == "score")
            .unwrap();
        let docs = &score["documentation"];
        assert_eq!(docs["kind"], "markdown");
        assert!(
            docs["value"]
                .as_str()
                .unwrap()
                .contains("Compute the player's score.")
        );
        let help = p
            .index
            .run("textDocument/signatureHelp", p.params(&uri, "42"))
            .unwrap();
        assert_eq!(&help["signatures"][0]["documentation"], docs);
        p.open("base.c","/// Updated description.\r\n/// @param bonus New value.\r\n/// @return Result.\r\nint score(int bonus){return bonus;}");
        let updated = p.index.run("textDocument/hover", at).unwrap();
        let value = updated["contents"]["value"].as_str().unwrap();
        assert!(value.contains("Updated description."));
        assert!(value.contains("`bonus` New value."));
        assert!(!value.contains("final score"));
    }

    #[test]
    fn remote_documentation_survives_conditional_native_stubs() {
        let mut p = Project::new();
        fs::write(
            p.dir.path().join("object.c"),
            r#"/*
 * Function name: query_prop
 * Description: Find the value of a property.
 */
//#define CFUN
#ifdef CFUN
mixed query_prop(string prop) = "query_prop";
#else
mixed query_prop(string prop){return 0;}
int unrelated(){return 1;}
#endif
"#,
        )
        .unwrap();
        let uri = p.open(
            "file.c",
            r#"void f(){"/object"->query_prop("x"); "/object"->unrelated();}"#,
        );
        let hover = p
            .index
            .run("textDocument/hover", p.params(&uri, "query_prop"))
            .unwrap();
        assert!(hover.to_string().contains("Find the value of a property."));
        assert!(!hover.to_string().contains("CFUN"));
        let other = p
            .index
            .run("textDocument/hover", p.params(&uri, "unrelated"))
            .unwrap();
        assert!(!other.to_string().contains("Find the value"));
    }

    #[test]
    fn documentation_uses_adjacent_comments_and_ignores_unrelated_text() {
        let mut p = Project::new();
        let uri = p.open(
            "docs.c",
            r#"/** Documented prototype. */
int proto(int n);
int proto(int n){return n;}
// A line of prose.
// Continued here.
int prose(){return 1;} // Trailing remark.
int next(){return 2;}
/* Standalone file note. */

int gap(){return 3;}
/* Function name: wrong
 * Description: Stale comment.
 */
int mismatch(){return 4;}
/* Function name: compact. Short summary. */
int compact(){return 5;}
"#,
        );
        for (name, summary) in [
            ("proto(", "Documented prototype."),
            ("prose(", "Continued here."),
            ("compact(", "Short summary."),
        ] {
            let hover = p
                .index
                .run("textDocument/hover", p.params(&uri, name))
                .unwrap();
            assert!(hover.to_string().contains(summary), "{hover}");
        }
        for name in ["next(", "gap(", "mismatch("] {
            let hover = p
                .index
                .run("textDocument/hover", p.params(&uri, name))
                .unwrap();
            let value = hover["contents"]["value"].as_str().unwrap();
            assert_eq!(value, format!("~~~lpc\nint {name})\n~~~\n\n`docs.c`"));
        }
    }
}
