use super::*;
use std::sync::atomic::Ordering;

fn indexed() -> Project {
    let p = Project::new();
    p.index.scanned.store(true, Ordering::Release);
    p
}

fn includes() -> Project {
    let mut p = Project::new();
    for dir in ["sys", "sub"] {
        fs::create_dir(p.dir.path().join(dir)).unwrap();
    }
    let config = ConfigBuilder::default()
        .lib_dir(p.dir.path().to_string_lossy())
        .system_include_dirs(vec!["/sys"])
        .build()
        .unwrap();
    p.index = Index::new(config.into());
    p
}

#[test]
fn local_rename_rejects_macro_references_in_the_file_and_nested_headers() {
    let mut p = indexed();
    p.open("inner.h", "#define GET() count\n");
    p.open("outer.h", "#include \"inner.h\"\n");
    for text in [
        "#define VALUE count\nint calc(int count) { return VALUE; }",
        "#include \"outer.h\"\nint calc(int count) { return GET(); }",
        "#define VALUE \\\n count\nint calc(){int count=1; return VALUE;}",
    ] {
        let uri = p.open("calc.c", text);
        let mut at = p.params(&uri, "count");
        at["newName"] = json!("amount");
        assert!(
            p.index.run("textDocument/rename", at.clone()).is_err(),
            "{text}"
        );
        assert!(
            p.index
                .run("textDocument/prepareRename", at)
                .unwrap()
                .is_null()
        );
    }
    let uri = p.open(
        "calc.c",
        "#define COUNTER counter\n#define GET(count) (count)\n#define LABEL \"count\"\nint calc(int count) { write(\"count\"); return count; }",
    );
    let mut at = p.params(&uri, "count;");
    at["newName"] = json!("amount");
    let edit = p.index.run("textDocument/rename", at).unwrap();
    assert_eq!(edit["changes"][uri.as_str()].as_array().unwrap().len(), 2);
}

#[test]
fn private_declarations_in_textual_includes_are_not_renamed_in_isolation() {
    let mut p = indexed();
    let part = p.open("part.c", "private int secret(){return 1;}");
    p.open(
        "parent.c",
        "#include \"part.c\"\nint get(){return secret();}",
    );
    let mut at = p.params(&part, "secret");
    at["newName"] = json!("hidden");
    assert!(p.index.run("textDocument/rename", at.clone()).is_err());
    assert!(
        p.index
            .run("textDocument/prepareRename", at.clone())
            .unwrap()
            .is_null()
    );
    p.open("parent.c", "inherit \"/part\"; int get(){return 0;}");
    assert!(p.index.run("textDocument/rename", at).is_ok());
}

#[test]
fn descendants_can_conflict_even_without_a_reference_to_the_old_name() {
    let mut p = indexed();
    let base = p.open("base.c", "nomask int orig(){return 1;}");
    let mut at = p.params(&base, "orig");
    at["newName"] = json!("already");
    p.open("child.c", "inherit \"/base\"; int already(){return 2;}");
    assert!(p.index.run("textDocument/rename", at.clone()).is_err());
    p.open("child.c", "inherit \"/base\";");
    p.open(
        "grandchild.c",
        "inherit \"/child\"; int already(){return 2;}",
    );
    assert!(p.index.run("textDocument/rename", at.clone()).is_err());
    p.open("grandchild.c", "int already(){return 2;}");
    assert!(p.index.run("textDocument/rename", at).is_ok());
}

#[test]
fn system_include_falls_back_to_the_sibling_and_never_an_unrelated_root_file() {
    let mut p = includes();
    let sibling = p.open("sub/local.h", "int sibling;\n");
    p.open("local.h", "int unrelated;\n");
    let uri = p.open(
        "sub/owner.c",
        "#include <local.h>\nint f(){return sibling;}",
    );
    for marker in ["local.h", "sibling"] {
        let def = p
            .index
            .run("textDocument/definition", p.params(&uri, marker))
            .unwrap();
        assert_eq!(def["uri"], json!(sibling));
    }
    let system = p.open("sys/local.h", "int configured;\n");
    let def = p
        .index
        .run("textDocument/definition", p.params(&uri, "local.h"))
        .unwrap();
    assert_eq!(def["uri"], json!(system));
    p.docs.remove(&system);
    p.docs.remove(&sibling);
    p.index.sync(&p.docs);
    assert!(
        p.index
            .run("textDocument/definition", p.params(&uri, "local.h"))
            .unwrap()
            .is_null()
    );
}

#[test]
fn definition_tracks_a_macro_include_across_edits() {
    let mut p = Project::new();
    for header in ["first.h", "second.h"] {
        let path = p.dir.path().join(header);
        fs::write(&path, "int value;\n").unwrap();
        let owner = p.open(
            "owner.c",
            &format!("#define HEADER \"{header}\"\n#include HEADER\nint f(){{ return value; }}"),
        );
        let def = p
            .index
            .run("textDocument/definition", p.params(&owner, "value"))
            .unwrap();
        assert_eq!(def["uri"], json!(file_uri(&path).unwrap()));
    }
}

#[test]
fn unchanged_quoted_include_follows_overlay_priority_on_open_and_close() {
    let mut p = includes();
    let shared = p.open("sys/shared.h", "int value;\n");
    let owner = p.open(
        "sub/main.c",
        "#include \"shared.h\"\nint f(){ return value; }",
    );
    let at = p.params(&owner, "value;");
    assert_eq!(
        p.index.run("textDocument/definition", at.clone()).unwrap()["uri"],
        json!(shared)
    );
    let local = p.open("sub/shared.h", "int value;\n");
    assert_eq!(
        p.index.run("textDocument/definition", at.clone()).unwrap()["uri"],
        json!(local)
    );
    p.docs.remove(&local);
    p.index.sync(&p.docs);
    assert_eq!(
        p.index.run("textDocument/definition", at).unwrap()["uri"],
        json!(shared)
    );
}

#[test]
fn completion_immediately_after_namespace_uses_the_correct_function_set() {
    let mut p = indexed();
    p.open(
        "a.c",
        "int first(){return 1;} private void hidden(){} int global;",
    );
    p.open("b.c", "void second(){}");
    for (ns, expected, excluded) in [
        (
            "::",
            vec!["first", "second"],
            vec!["write", "hidden", "global", "own"],
        ),
        (
            "parent::",
            vec!["first"],
            vec!["second", "write", "hidden", "global", "own"],
        ),
        ("efun::", vec!["write"], vec!["first", "second", "own"]),
        ("missing::", vec![], vec!["first", "second", "write", "own"]),
        ("// efun::", vec![], vec!["first", "second", "write", "own"]),
    ] {
        let text = format!("inherit \"/a\" parent; inherit \"/b\"; int own(){{return {ns}");
        let uri = p.open("client.c", &text);
        let cursor = position(&text, text.len());
        let items = p
            .index
            .run(
                "textDocument/completion",
                json!({"textDocument":{"uri":uri},"position":cursor}),
            )
            .unwrap();
        let items = items.as_array().unwrap();
        for label in expected {
            let found = items
                .iter()
                .find(|v| v["label"] == label)
                .unwrap_or_else(|| panic!("{ns} should offer {label}"));
            assert_eq!(
                found["textEdit"]["range"],
                json!(Range::new(cursor, cursor))
            );
        }
        for label in excluded {
            assert!(
                !items.iter().any(|v| v["label"] == label),
                "{ns} offered {label}"
            );
        }
    }
}

#[test]
fn private_caller_in_an_included_fragment_prevents_partial_edits() {
    let mut p = indexed();
    p.open("calls.h", "int get(){return secret();}");
    let owner = p.open(
        "owner.c",
        "private int secret(){return 1;}\n#include \"calls.h\"\n",
    );
    let mut at = p.params(&owner, "secret");
    at["newName"] = json!("hidden");
    assert!(p.index.run("textDocument/rename", at).is_err());
}

#[test]
fn local_rename_checks_definitions_in_its_includer() {
    let mut p = indexed();
    let part = p.open("part.c", "int get(int count){return READ;}");
    p.open("main.c", "#define READ count\n#include \"part.c\"\n");
    let mut at = p.params(&part, "count");
    at["newName"] = json!("amount");
    assert!(p.index.run("textDocument/rename", at).is_err());
}

#[test]
fn a_namespace_inside_a_string_or_block_comment_does_not_trigger_completion() {
    let mut p = indexed();
    for text in [r#"void f(){write("efun::");}"#, "/* efun:: */"] {
        let uri = p.open("test.c", text);
        let cursor = position(text, text.find("::").unwrap() + 2);
        let items = p
            .index
            .run(
                "textDocument/completion",
                json!({"textDocument":{"uri":uri},"position":cursor}),
            )
            .unwrap();
        assert_eq!(items, json!([]));
    }
}

#[test]
fn dynamic_go_to_definition_lists_exact_public_implementations_only() {
    let mut p = indexed();
    let caller = p.open(
        "std/object.c",
        "void recursive_rm(object ob){ob->move(ob->start());}\nvoid move(int dest){}",
    );
    let sibling = p.open(
        "std/item.c",
        "int move(int dest);\nint move(int dest){return dest;}",
    );
    let external = p.open("area/room.c", "int move(string who){return 0;}");
    p.open("prefix.c", "void move_all(){}");
    p.open("forward.c", "void move();");
    p.open("private.c", "private void move(){}");
    p.open("hidden.c", "protected void move(){}");
    p.open("static.c", "static void move(){}");
    p.open("variable.c", "int move;");
    let mut at = p.params(&caller, "move(ob");
    let choices = p.index.run("textDocument/definition", at.clone()).unwrap();
    let locations: Vec<Location> = serde_json::from_value(choices).unwrap();
    let uris: Vec<_> = locations.iter().map(|l| &l.uri).collect();
    assert_eq!(uris, [&caller, &sibling, &external]);
    assert_eq!(locations[1].range.start, Position::new(1, 4));
    for method in [
        "hover",
        "references",
        "documentHighlight",
        "prepareRename",
        "rename",
    ] {
        at["newName"] = json!("travel");
        let answer = p
            .index
            .run(&format!("textDocument/{method}"), at.clone())
            .unwrap();
        assert!(answer.is_null(), "{method} returned {answer}");
    }
    let start = p.params(&caller, "start(");
    assert!(
        p.index
            .run("textDocument/definition", start.clone())
            .unwrap()
            .is_null()
    );
    let provider = p.open("provider.c", "string start(){return \"/home\";}");
    let found = p
        .index
        .run("textDocument/definition", start.clone())
        .unwrap();
    assert_eq!(found[0]["uri"], json!(provider));
    p.open("provider.c", "string finish(){return \"/home\";}");
    assert!(
        p.index
            .run("textDocument/definition", start)
            .unwrap()
            .is_null()
    );
}

#[test]
fn known_receivers_and_unqualified_calls_do_not_search_unrelated_objects() {
    let mut p = indexed();
    let target = p.open("target.c", "int score(){return 1;} private void hide(){}");
    p.open(
        "unrelated.c",
        "int score(){return 2;} void hide(){} void elsewhere(){}",
    );
    let caller=p.open("caller.c",r#"void f(){"/target"->score(); "/target"->hide(); this_object()->elsewhere(); elsewhere();}"#);
    let score = p
        .index
        .run("textDocument/definition", p.params(&caller, "score()"))
        .unwrap();
    assert_eq!(score["uri"], json!(target));
    for marker in ["hide()", "elsewhere(); elsewhere", "elsewhere();}"] {
        assert!(
            p.index
                .run("textDocument/definition", p.params(&caller, marker))
                .unwrap()
                .is_null(),
            "{marker}"
        );
    }
}

#[test]
fn dynamic_lookup_avoids_duplicate_native_stubs_and_keeps_utf16_positions() {
    let mut p = indexed();
    let caller = p.open("caller.c", "void f(object ob){ob->count();}");
    p.open(
        "service.c",
        "#ifdef CFUN\nint count() = \"count\";\n#else\n/*💖*/ int count(){return 1;}\n#endif\n",
    );
    let at = p.params(&caller, "count(");
    let choices = p.index.run("textDocument/definition", at).unwrap();
    let locations: Vec<Location> = serde_json::from_value(choices).unwrap();
    assert_eq!(locations.len(), 1);
    assert_eq!(locations[0].range.start, Position::new(3, 11));
}

#[test]
fn disabled_methods_are_not_candidates_and_else_definitions_win() {
    let mut p = indexed();
    let caller = p.open(
        "caller.c",
        "void f(object ob){ob->inactive(); ob->choice(); ob->nested();}",
    );
    let provider = p.open(
        "provider.c",
        r#"#if 0
int inactive(){return 0;}
int choice(){return 0;}
#else
int choice(){return 1;}
#if 1
#if 0
void nested(){}
#elif 1
void nested(){}
#endif
#endif
#endif
"#,
    );
    let inactive = p.params(&caller, "inactive()");
    assert!(
        p.index
            .run("textDocument/definition", inactive)
            .unwrap()
            .is_null()
    );
    for (name, row) in [("choice()", 4), ("nested()", 9)] {
        let at = p.params(&caller, name);
        let choices = p.index.run("textDocument/definition", at).unwrap();
        let locations: Vec<Location> = serde_json::from_value(choices).unwrap();
        assert_eq!(locations.len(), 1);
        assert_eq!(locations[0].uri, provider);
        assert_eq!(locations[0].range.start.line, row);
    }
}

#[test]
fn conditional_definitions_follow_unsaved_includes() {
    let mut p = indexed();
    fs::write(p.dir.path().join("features.h"), "#define ENABLED 0\n").unwrap();
    p.open(
        "provider.c",
        "#include \"features.h\"\n#if ENABLED\nvoid play(){}\n#else\nvoid play(){}\n#endif\n",
    );
    let uri = p.open(
        "caller.c",
        "void f(object ob){ob->play(); \"/provider\"->play();}",
    );
    for (enabled, line) in [(1, 2), (0, 4)] {
        p.open("features.h", &format!("#define ENABLED {enabled}\n"));
        let dynamic = p
            .index
            .run("textDocument/definition", p.params(&uri, "play(); "))
            .unwrap();
        let direct = p
            .index
            .run("textDocument/definition", p.params(&uri, "play();}"))
            .unwrap();
        assert_eq!(dynamic[0]["range"]["start"]["line"], line, "{dynamic}");
        assert_eq!(direct["range"]["start"]["line"], line, "{direct}");
    }
}

#[test]
fn missing_literal_receivers_never_offer_unrelated_methods_after_edits() {
    let mut p = indexed();
    let unrelated = p.open("unrelated.c", "void score(){}");
    let text = r#"#define MISSING ("/missing")
void f(object ob){"/missing"->score(); MISSING->score(); ob->score();}"#;
    for suffix in ["", " "] {
        let uri = p.open("caller.c", &format!("{text}{suffix}"));
        for marker in ["score(); MISSING", "score(); ob"] {
            let at = p.params(&uri, marker);
            let location = p.index.run("textDocument/definition", at).unwrap();
            assert!(location.is_null(), "{location}");
        }
        let dynamic = p
            .index
            .run("textDocument/definition", p.params(&uri, "score();}"))
            .unwrap();
        assert_eq!(dynamic[0]["uri"], json!(unrelated));
    }
}
