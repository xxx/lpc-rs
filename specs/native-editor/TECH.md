# Native line editor implementation

## Context

The [command task](../../src/command/command_task.rs) already retries a
connection's input as a unit. [File access](../../src/interpreter/efun/file_access.rs)
applies the master's policy and [deferred effects](../../src/interpreter/stm/effects.rs)
deliver file changes after commit.

## Proposed changes

Keep Rust editor state in a process-owned world cell. The text engine parses
and applies commands to a private copy without I/O. The editor integration
authorizes file operations and stages output and saves on the current attempt.
Both LPC efuns and interactive command dispatch use the same engine.

Reserve the target's canonical parent directory and filename transactionally
while a save is pending. Accepted commits publish saves to a VM-owned task.
The ordinary effects queue releases the save in order, and dropping the queue
also releases it if the initiating task is canceled. The save checks expected
contents and preserves the existing permissions through the temporary sibling
replacement. A follow-up transaction publishes the result and releases the
reservation. A save result can update only the session that
requested it. The contents check covers competing editor saves. External
writers can still modify the file between the check and the replacement.

## Testing and validation

Exercise normal LPC entry points, permission refusal, distinct object
sessions, attempt abort and retry, changed source contents, failed delivery,
and interactive input returning to the dispatcher. Run workspace tests,
Clippy, and formatting checks.
