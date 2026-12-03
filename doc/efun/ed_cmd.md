# ed_cmd

`string ed_cmd(string line)`

Feed one line to the calling object's LPC-driven editor and return display
text. An empty result means the command has no output. Calling without an
active LPC-driven session raises a runtime error. Input is limited to 8,192
bytes per call, and a buffer holds up to 1 MiB and 16,384 lines. When a
substitution exceeds the matching budget, the editor keeps the buffer as it was.

In text-entry mode, a single dot ends text entry. All other lines, including
empty lines, become buffer content. In command mode, most operations take a
line address or inclusive `first,last` range. An address can be a one-based
line number, `.` for the current line, or `$` for the last line. `%` selects
the entire buffer. A missing range starts at the first line or ends at the
last line, respectively. Without an address, commands default to the current
line.

| Command | Behavior |
| --- | --- |
| `a`, `i` | Enter text after the last addressed line or before the first addressed line. |
| `c`, `d` | Replace the addressed lines with text entry or delete them. |
| `p`, `n` | Print addressed lines, with line numbers for `n`. A bare address prints its line or range. An empty command prints the next line. |
| `/pattern/`, `?pattern?` | Search forward or backward from the current line, wrap, and print the matching line. |
| `s/pattern/text/`, `s/pattern/text/g` | Replace the first or all matches per addressed line. Replacement text is literal. Search and substitution use the [native regex dialect](regexp.md#dialect). Escape the delimiter to include it in an argument. |
| `f`, `h` | Show the filename or help. |
| `w [path]`, `wq [path]`, `x [path]` | Save the whole buffer. `wq` and `x` close it after a successful write. |
| `q`, `Q` | Quit a clean buffer or force-quit and discard edits. |

Save checks the master's `valid_write` with operation `"ed_cmd"` or
`"ed"` for the interactive editor. The current file can be replaced if its
contents still match the version opened or last saved by this editor. To
save under a different name, use an unused path. The editor accepts regular
UTF-8 files and replaces the target through a temporary sibling while preserving existing permissions. Other
filesystem writers can still modify the file between the contents check and
the replacement.

The save is staged in the current transaction. File reads see the old
contents until the save succeeds. The editor publishes the filesystem
result after commit and retains the draft if the write fails.
In LPC-driven editing, the staging message comes back from `ed_cmd`. The
next command shows the result when the editor stays open. Check
[`query_ed_mode`](query_ed_mode.md) in a subsequent task to detect closure
after `wq` or `x`.

### Example

```c
string create_notes()
{
    ed_start("/notes.txt");
    ed_cmd("a");
    ed_cmd("Remember to update the room descriptions.");
    ed_cmd(".");
    return ed_cmd("wq");
}
```
