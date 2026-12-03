# ed_start

`string ed_start(string path = "", int restricted = 0)`

Open a native line editor for the calling object and return a display message
identifying the buffer. This form leaves input and prompts to LPC. Call
[`ed_cmd`](ed_cmd.md) on the same object to process each input line.

An empty path opens an unnamed buffer. A path is relative to the calling
object, is checked by `valid_read` with operation `"ed_start"`, and opens
an empty named buffer if the file is absent. A second session on the same
object, invalid file data, or denied read raises a runtime error.

A nonzero `restricted` permits saving only to the original filename. A
restricted unnamed buffer can edit text but cannot save to disk.

### See also

[`ed`](ed.md), [`ed_cmd`](ed_cmd.md), [`query_ed_mode`](query_ed_mode.md)
