# all_inventory

`object *all_inventory(object ob = this_object())`

Returns the live objects directly inside `ob`. Use [`deep_inventory`](deep_inventory.md)
to include the contents of nested containers.

The newest arrival comes first by default. Set `LPC_INVENTORY_NEWEST_FIRST=false`
at startup to put the earliest arrival first in each inventory. An object that
leaves and comes back counts as a new arrival. Moving an object to its current
environment leaves its position unchanged.

The same order applies to rooms, carried items, and container contents.
[`present`](present.md), object scopes in [`parse_command`](parse_command.md),
and command lookups follow that order. Explicit arrays keep their supplied order.

Objects destroyed in the current transaction are excluded immediately. An
uncaught error rolls back the destruction; catching the error preserves it.

### See also:

`deep_inventory`, `environment`, `all_environment`
