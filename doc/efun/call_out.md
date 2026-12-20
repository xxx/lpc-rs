# call_out

`mixed call_out(function f, int | float seconds_delay, [int | float seconds_repeat = 0])`

Call a function after a delay, and possibly repeating on a regular interval.

Returns an integer timer ID, starting at `1` in each VM. Zero is reserved for
an unset handle; `query_call_out(0)` returns `0` and `remove_call_out(0)` returns
`-1`. Store the returned ID rather than relying on consecutive values, since
cancelled or retried transactions can consume IDs.

The call out is scheduled only when the current transaction commits; a failed
transaction schedules nothing. If `seconds_delay` is 0 or negative, the function
is prioritized immediately after that commit.

If `seconds_repeat` is positive, the function will be called repeatedly at that
interval, after the initial delay.

If `seconds_repeat` is 0 or negative, the function will only be called once.

Floating point times are truncated to whole milliseconds. A repeat interval
that truncates to zero schedules one firing. NaN, infinite values, and times
outside the duration or timer clocks' supported ranges raise a runtime error.

A firing that cannot start, because the receiver could not be loaded or has no
such function, removes the call out, repeating or not; a firing that ran and
threw leaves a repeating call out repeating. Either error goes to the master's
`error_handler`.

Destroying the object that called `call_out` cancels its timers, including a
firing already dispatched for execution. If destruction commits first, the
driver discards the firing's uncommitted effects and skips the callback on
retry. Cancellation does not invoke `error_handler`. If the scheduling object
remains live, errors caused by a destroyed function pointer owner or
receiver still reach the master.

Recompilation preserves the schedule and repeat interval. A named callback uses
the corresponding compatible function in the updated receiver; a removed or
incompatible definition fails when it fires. An anonymous callback keeps its
original code, captured variables and global-cell layout. Compatible globals
remain shared with the updated object. See `request_object_recompile` for the
binding and compatibility rules.

The callback runs in its own transaction with a fresh execution allowance.
Calling `reset_room()` directly from `create_room()` keeps NPC creation,
movement, and their callbacks inside the room's creation transaction. Using
`call_out(reset_room, 0)` lets room creation commit before that work starts.
Use this when the room may safely exist before its reset finishes; it changes
the ordering and rollback behavior. It does not fix an infinite loop in the
reset itself. If either transaction times out, its runtime diagnostic names
the interrupted source location and shows the available LPC stack.

By default, a call out starts with `this_player()` set to `nil`. Set
`LPC_CALL_OUT_PRESERVE_PLAYER=true` in the environment or the explicit driver
configuration file to preserve the scheduling player. The unprefixed
`CALL_OUT_PRESERVE_PLAYER` spelling is also accepted. The setting is fixed for
the VM's lifetime and is independent of null representation.

When enabled, the timer captures `this_player()` at the `call_out` invocation,
including an NPC or a value established by `set_this_player`. Each firing and
transaction retry starts with that captured player. Changes made after
scheduling or inside an earlier firing do not replace it. A timer scheduled
inside a callback captures the player current at that new invocation.

A missing or destructed player becomes `nil` (integer zero in zero mode).
The timer does not keep a destructed player alive and never substitutes its
owner. `this_interactive()` remains `nil`, even for a captured player with a
connection. Receiver loading and initialization before the callback still run
without player context; preservation applies to the callback's transaction.

You can also bind the player with a partial application or capture it in a
closure, independently of this setting. `previous_object()` in the called
function is the object that owns the function pointer. This can
differ from the object that called `call_out`, which owns the timer returned by
`query_call_out` and `query_call_outs`.

### Examples

```c
int call_out_id = call_out(&dump("i'm on a delay!"), 5);

object ob = clone_object("/lib/test/test_object");

// Any function pointer (with a known receiver) can be passed to call_out, including closures.
int call_out_id1 = call_out(&ob->add_two(4, 6), 1.5);
int call_out_id3 = call_out(&call_other(ob, "add_two", 4, 6), 1.5);
int call_out_id2 = call_out((: ob->add_two(4, 6) :), 1.5);

// Composed functions work as well.
int call_out_combo_id = call_out(dump @ (: ob->add_two(4, 6) :), 2.45);

// With CALL_OUT_PRESERVE_PLAYER enabled:
void notify_player() {
    object player = this_player();
    if (player) player->catch_msg("boo!");
}
call_out(notify_player, 1.5);

// Explicit capture works with either setting:
void my_good_call_out(object player) {
    if (player) player->catch_msg("boo!");
}
call_out(&my_good_call_out(this_player()), 1.5);
// -- OR --
object player = this_player();
call_out((: my_good_call_out(player) :), 1.5);
```

Note that function pointers will evaluate their arguments immediately, while functions
called within closures will not. Make sure that values of things like `this_player()`
are what you expect!

### See Also

`remove_call_out`, `query_call_out`, `query_call_outs`, `previous_object`, `request_object_recompile`
