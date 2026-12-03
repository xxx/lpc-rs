# ed

`void ed(string path = "")`

Start the native line editor on the interactive command giver. An omitted or
empty path opens an unnamed buffer. The master checks read permission for a
named path and write permission on each save using the object and program
that called `ed`. Paths are relative to that object. The write check runs
when the player issues a save command.

The editor handles each line before ordinary command dispatch. An outstanding
[`input_to`](input_to.md) or [`get_char`](get_char.md) takes precedence.
The editor sends its first prompt after the opening banner. The prompt is
`:` in command mode and empty during text entry. Quitting,
disconnecting, or transferring the connection ends the interactive session.
Calling `ed` without an interactive player or with an existing editor on
that player raises an error.

Use `h` inside the editor for a list of commands. The full command syntax
and save rules are in [`ed_cmd`](ed_cmd.md). On a failed save, the driver
reports the error to the player and keeps the buffer open.

A mudlib can provide its own input and prompts with [`ed_start`](ed_start.md),
[`ed_cmd`](ed_cmd.md), and [`query_ed_mode`](query_ed_mode.md).

### Example

```c
void edit_notes()
{
    ed("/notes.txt");
}
```
