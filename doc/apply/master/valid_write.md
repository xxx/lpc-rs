# valid_write

`int valid_write(string path, string func, object caller, string program)`

The driver applies `valid_write` in the master before every efun that
changes the filesystem — `write_file`, `rm`. A non-zero return allows the
change; zero refuses it, and the efun raises `<efun>: permission denied` in
the caller. A path that leads out of the lib fails before this apply.

The arguments are those of `valid_read`: `path` the canonical absolute
in-game path; `func` the efun's name (`"write_file"`, `"rm"`); `caller` the
object whose code called the efun; `program` the in-game path of the file
that defines the calling code, extension included, or 0 when nothing called
the efun from LPC. Who may inherit a privileged program is `valid_inherit`'s
decision.

The change is refused when the master does not define `valid_write`, so a
master that never defines it has a read-only lib. For file efuns the apply
runs inside the task requesting the write, and an error thrown here is
propagated to that task. File changes are delivered after commit.

For an interactive [`ed()`](../../efun/ed.md) save, the apply runs in the
later task handling the player's editor input. The `func` argument is
`"ed"`, and `caller` and `program` identify the LPC code that opened the
editor. `this_player()` is the connected player editing the file and
`previous_object()` is that player. [`ed_cmd()`](../../efun/ed_cmd.md) saves
use `"ed_cmd"` and the ordinary caller context of that call.

`compile_string` and `syntax_tree` also ask this apply to authorize supplied
source under a source identity, even though neither writes a source file. They
pass its canonical `.c` name and their efun name as `func`, then separately ask
`valid_load`. Load permission alone does not authorize supplying code for that
name. `syntax_tree` checks and renders source without creating or initializing
an object, and still asks when the diagnostic identity already names a loaded
object; that object and its file are unchanged.

### Examples

```c
// Only code under /secure writes, and only under /data.
int valid_write(string path, string func, object caller, string program) {
    return program && program[0..7] == "/secure/" && path[0..5] == "/data/";
}
```

### See also

`valid_read`, `write_file`, `rm`
