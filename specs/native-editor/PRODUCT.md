# Native line editor

## Summary

LPC objects can edit text through native line-editor efuns. An interactive
player can also use the same editor directly through the connection.

## Behavior

1. `ed_start([path [, restricted]])` opens one buffer for the calling object.
   A missing file opens an empty buffer. With no path, the buffer is unnamed.
   `ed_cmd(line)` processes one line and returns editor output.
   `query_ed_mode()` returns -1 for a closed session, 0 in command mode, or
   the next input line number in text-entry mode. Starting a second session
   on the same object reports an error.
2. `ed([path])` opens a session on the command giver's connection. Its own
   prompt and output accompany editing. Quitting returns to ordinary input.
   The caller supplies the permissions for file access. A connection transfer
   or disconnect ends interactive editing. An existing input callback receives its
   next input before the editor resumes.
3. The command set includes append, insert, change, print, number, delete,
   forward and backward search, substitution, save, quit, and help. Use
   line numbers, current and last line, and inclusive ranges. A single dot
   ends text entry. The efun reference defines the grammar and limits.
4. Opening a named file checks the master's read policy and requires a regular text file. Saving checks the
   write policy on every request. Restricted editing permits saving only to
   the original file. Whole-file saves preserve UTF-8 text and newline
   termination. A save to a new name requires that name to be unused.
5. Save reports the filesystem result after the task commits. A failed save,
   including detection of changed source contents, keeps the edits available.
   Save-and-quit closes after a successful save. In an LPC-driven session,
   `ed_cmd` returns a staging message and the next command reports the
   result if the session remains active.
6. An aborted task discards the attempted edit and its effects. Independent
   objects have independent sessions. Two driver editor saves cannot race to
   replace the same resolved path.
