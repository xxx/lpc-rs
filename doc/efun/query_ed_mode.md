# query_ed_mode

`int query_ed_mode()`

Return the current mode of the calling object's native editor. The result
is `-1` when there is no session, `0` in command mode, or the next one-based
input line number in text-entry mode.

A staged save-and-quit stays open until the write succeeds. A later task
sees the resulting mode after the save finishes.

### See also

[`ed`](ed.md), [`ed_start`](ed_start.md), [`ed_cmd`](ed_cmd.md)
