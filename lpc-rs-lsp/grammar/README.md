These generated files come from tree-sitter-lpc-rs at
`482dd4028db39bc1b56a7fa901ec76e3fb3a53d7`, the revision used by zed-lpc.
Keeping the C parser here lets Cargo build the server without Node.js, Zed
or a sibling grammar checkout. To update, copy `src/parser.c`,
`src/tree_sitter/parser.h` and the license from the tested grammar commit,
then update this revision and rerun the workspace tests.
