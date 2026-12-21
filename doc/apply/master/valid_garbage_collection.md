# valid_garbage_collection

`int valid_garbage_collection(object caller, string program)`

The driver asks the master for permission on every
[`request_garbage_collection()`](../../efun/request_garbage_collection.md)
call, including a request from the master itself. The apply runs in the
requesting transaction. Returning a nonzero integer permits the request.
Zero, a missing master or a missing hook denies it. An error propagates to
the caller. Calling the apply directly has no effect on the collector.

`caller` is the requesting object and `program` is the source file defining
the call, including the leading slash and extension when available. An
inherited function can have a different defining program from its receiver.
A simulated efun wrapper supplies its own object and source. The master
retains the requesting task's player and interactive context. Check the
actual command issuer when restricting a command to administrators.

The periodic collector runs independently of this hook.

```c
int valid_garbage_collection(object caller, string program) {
    return caller == this_object();
}
```
