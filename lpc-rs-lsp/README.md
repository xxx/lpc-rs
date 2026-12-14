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
      "initialization_options": {
        "receiver_types": {
          "this_player": "/std/living",
          "this_interactive": "/std/player_sec",
          "environment": "/std/container"
        }
      },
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

### Receiver hints

An LPC `object` can implement different programs at runtime. The optional
`receiver_types` map associates a function name with a likely return program
for this mudlib. The example above uses Edge's paths. Each value names an
existing file under `--lib-dir` using an absolute in-game path with optional
`.c`. No programs are assumed by default. An invalid entry is ignored and
logged on stderr.

Hints supply public methods for completion after `->`, go to definition,
hover, signature help and reference search. For example, `this_player()`
and a macro defined as `#define TP this_player()` use the same hint.
`environment(this_player())` uses the outer call's hint. An alias such as
`#define ENV environment` works with `ENV(ob)` too. Literal path receivers
and `this_object()` keep their usual meaning.

Hover identifies the configured program. Hinted matches may include methods
overridden at runtime. They cannot authorize a rename, and hints do not affect
compilation, runtime type checks or whether an object can be absent.

Editors can send `initializationOptions.receiver_types` on startup or replace
the map with `workspace/didChangeConfiguration` under `settings.receiver_types`.
Send an empty object for `receiver_types` to clear it.

## Behavior

- Opening or saving a file checks open `.c` objects in the configured mudlib.
  A `.c` file included as source is checked through each active parent, so it
  sees the macros and declarations in scope at the include site. The compiler
  confirms actual includes before skipping a standalone check. Inheritance
  and disabled directives leave standalone checks intact.
- The configured simul-efun object is considered even when closed. Other closed
  parents are discovered by the workspace scan. The server refreshes the
  diagnostics when the scan finds possible parents. Until then a standalone
  check can briefly report missing context.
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
- Hover, completion details and signature help show documentation from the
  resolved function's source, including unsaved comments. Place a block
  comment (`/* ... */` or `/** ... */`) or consecutive `//` or `///` lines
  immediately above a function or its prototype. Leave a blank line to keep
  an unrelated comment separate. The server recognizes `Function name`,
  `Description`, `Arguments`, `Returns`, `@param` and `@return` fields.
- Go to definition on a literal include or inherit path opens its source.
  Lookup follows visible declarations through includes, inherits, named
  parents, auto-includes, auto-inherits and simulated efuns.
- Type `::` for inherited functions, `parent::` for a named parent or
  `efun::` for built-ins. Completion works before the first letter of the name.
- Type `->` after a known receiver to list its public methods. Navigation,
  references, signatures and hover use the same lookup. This covers
  `this_object()`, literal object paths and simple object macros from headers.
  Compiler checks supply expanded inherit paths and constant string receivers
  for open objects. Changing a buffer discards those results until the next
  successful check.
- If the receiver of `ob->method()` is unknown, Go to Definition returns
  indexed public implementations with the exact method name, one per source
  file. An explicit object path that cannot be resolved gives no match.
  Conditional definitions are checked with the compiler preprocessor,
  including unsaved headers. A conditional candidate is omitted if the
  server cannot confirm its branch is active.
- Zed opens multiple matches together in a multibuffer. Use Open File on an
  excerpt to jump into its source. A single match may open directly.
  These are navigation choices only. Hover, completion, references and rename
  still require a resolved binding or their usual receiver hints.
- Rename works for locals, parameters and unambiguous functions and globals.
  A macro that may refer to a local binding prevents its rename. Function
  and global renames require a completed workspace scan. The server declines
  to rename private declarations in textual includes and checks descendant
  objects for name conflicts even when they never use the original name.
  Uncertain references, matching callback strings or macros, and documented
  driver hooks can also prevent a rename. Review edits before applying them.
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
inheritance. Runtime receivers without a hint can remain unresolved. Computed strings, unindexed files and runtime references can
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
