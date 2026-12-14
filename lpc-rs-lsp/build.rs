use std::{env, fs, path::PathBuf};

fn main() {
    println!("cargo:rerun-if-changed=grammar");
    cc::Build::new()
        .include("grammar")
        .file("grammar/parser.c")
        .warnings(false)
        .compile("tree-sitter-lpc");
    let directory = PathBuf::from("../doc/efun");
    println!("cargo:rerun-if-changed={}", directory.display());
    let mut files: Vec<_> = fs::read_dir(directory)
        .expect("efun documentation directory")
        .map(|entry| entry.expect("efun documentation file").path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "md"))
        .collect();
    files.sort();
    let mut code =
        String::from("fn documentation(name: &str) -> Option<&'static str> { match name {\n");
    for path in files {
        let name = path.file_stem().unwrap().to_string_lossy();
        let text = fs::read_to_string(&path).expect("UTF-8 efun documentation");
        code.push_str(&format!("{name:?} => Some({text:?}),\n"));
    }
    code.push_str("_ => None, } }\n");
    fs::write(
        PathBuf::from(env::var_os("OUT_DIR").unwrap()).join("efun_docs.rs"),
        code,
    )
    .expect("generated efun documentation");
    println!("cargo:rerun-if-changed=../doc/apply");
    let mut hooks = std::collections::BTreeSet::new();
    for category in fs::read_dir("../doc/apply").expect("apply documentation directory") {
        let path = category.expect("apply documentation category").path();
        if !path.is_dir() {
            continue;
        }
        for entry in fs::read_dir(path).expect("apply reference directory") {
            let path = entry.expect("apply reference").path();
            if path.extension().is_some_and(|e| e == "md")
                && let Some(name) = path.file_stem().and_then(|s| s.to_str())
                && !matches!(name, "README" | "parser_handlers")
            {
                hooks.insert(name.to_owned());
            }
        }
    }
    fs::write(
        PathBuf::from(env::var_os("OUT_DIR").unwrap()).join("driver_hooks.rs"),
        format!(
            "const DRIVER_HOOKS: &[&str] = &{:?};",
            hooks.into_iter().collect::<Vec<_>>()
        ),
    )
    .expect("driver hook list");
}
