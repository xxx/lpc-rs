# process_input

`mixed process_input(string line)`

The driver applies `process_input` to a living before dispatching a command
line, from the connection and from `command()`, after the master's
`modify_command` has seen it. A string result replaces the
line; `0`, distinct `nil`, or no such function dispatches the line as typed; any other result
consumes the line — nothing else runs. In `process_input`, `previous_object()`
is the living itself. Input handled by [`ed()`](../../efun/ed.md),
`input_to`, or `get_char` reaches its handler before ordinary dispatch and
bypasses this apply.

### See also

`command`, `add_action`, `add_rule`, `notify_fail`, `command_not_found`,
`modify_command`, `previous_object`
