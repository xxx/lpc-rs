# lpc-rs-lsp

A stdio language server for the lpc-rs dialect of LPC.

## Running

Build with `cargo build --workspace`, then configure your editor's LSP client to
launch:

```sh
/path/to/lpc-rs/target/debug/lpc-rs-lsp --lib-dir /path/to/mudlib
```

Pass `--config /path/to/driver.env` to load the same explicit environment file as
the compiler. Environment variables override values in that file; `--lib-dir`
overrides `LIB_DIR` / `LPC_LIB_DIR`. Without a configured root, the first editor
workspace folder is the mudlib root, falling back to the server's working directory.
The environment file is not loaded automatically.

The compiler uses the existing `SYSTEM_INCLUDE_DIRS` (colon-separated),
`AUTO_INCLUDE_FILE`, `AUTO_INHERIT_FILE`, `SIMUL_EFUN_FILE`, and
`MAX_INHERIT_DEPTH` settings, including their `LPC_`-prefixed forms.

Associate your LPC files with a distinct `lpc` filetype in the editor so that `.c`
does not select its C language server. The launch command above runs the server;
editor-specific client configuration is still required.

### Zed

Install the zed-lpc extension, which registers the LPC language and the
`lpc-rs-lsp` server. Put the following in the open project's
`.zed/settings.json`, adjusting paths for the mudlib.

```json
{
  "file_types": { "LPC": ["c", "h"] },
  "languages": { "LPC": { "format_on_save": "off" } },
  "lsp": {
    "lpc-rs-lsp": {
      "binary": {
        "arguments": ["--lib-dir", "mud/lib", "--config", "dev.env"]
      }
    }
  }
}
```

Set `lsp.lpc-rs-lsp.binary.path` if the executable is outside the project's
PATH. Open an object and check that Zed displays LPC. Run
`editor: restart language server` after updating the executable. The example
keeps formatting manual so saves preserve existing indentation.

## Behavior

- Opening or saving a file checks all open `.c` objects in the configured mudlib.
- Checks read an immutable snapshot of open buffers, including unsaved headers
  and inherited objects, falling back to disk for other files.
- Errors and warnings appear at their source locations, including included and
  inherited files. Secondary compiler labels become related diagnostic locations.
- Edits clear existing diagnostics immediately; fresh checks run on the next
  save. Results from an older set of buffers are discarded. Closing a file clears
  its results and rechecks remaining objects against the updated set of buffers.
- Completion, hover, signature help, go to definition, find references,
  document highlights and symbol search use the LPC syntax tree. Locals
  shadow globals. Qualified calls such as `efun::write` keep their namespace.
  Hover on an efun for its bundled Markdown reference.
- Go to definition on a literal include or inherit path opens its source.
  Lookup follows visible declarations through includes, inherits, named
  parents, auto-includes, auto-inherits and simulated efuns.
- Type `->` after a known receiver to list its public methods. Navigation,
  references, signatures and hover use the same lookup. This covers
  `this_object()`, literal object paths and simple object macros from headers.
  Compiler checks supply expanded inherit paths and constant string receivers
  for open objects. Changing a buffer discards those results until the next
  successful check.
- Rename works for locals, parameters and unambiguous functions and globals.
  Private declarations stay within the defining object. Other project renames
  require the background scan to finish. The server rejects nonlocal renames
  when it finds uncertain references, matching callback strings or macros,
  documented driver hooks, or conflicting names in affected files. Review the
  proposed edits before applying them.
- Document and selection formatting adjust leading indentation using the
  editor's tab settings. They leave incomplete files alone and preserve
  multiline strings, comment interiors and preprocessor continuations.
- Requests use UTF-16 positions and full document text synchronization.

The server checks source without executing LPC or starting a gamedriver.
Configured simul-efuns are compiled for their declarations; their `create()` does
not run. The edited object's analysis stops before code generation, while
inherited objects currently compile fully.

## Current limits

Each server process uses one mudlib configuration. The compiler checks open
`.c` objects on open and save, including their headers. The syntax index can
differ from the compiler on conditional code, complex macros and multiple
inheritance. A call through a runtime receiver such as `this_player()` has no
known target. Computed strings, unindexed files and runtime references can
escape a rename. Renaming a persisted global does not migrate saved data.

The server indexes UTF-8 `.c`, `.h` and `.lpc` files under the mudlib root in
the background. Results can be partial during startup. The scan skips
symlinks, hidden directories, binaries, node_modules, target and files over
2 MiB. Open buffers override disk contents. Restart the language server
after external changes to refresh the index.

Diagnostic source snapshots are released after each batch of checks. The existing
compiler and driver continue using their default diagnostic storage.

## Verification

`cargo test --workspace` covers the protocol lifecycle, document versions, efun
help, Unicode positions, and checking unsaved includes and inherits, alongside
the existing compiler and runtime tests.
