# deep_inventory

`object *deep_inventory(object ob = this_object())`

Returns the live contents of `ob` in depth-first order. Each container's
contents appear immediately after it. Each level follows the order configured
for [`all_inventory`](all_inventory.md). Each object appears once and `ob`
itself is excluded, even when a containment cycle leads back to it.

Objects destroyed in the current transaction are excluded immediately, and
destroyed containers are not traversed. An uncaught error rolls back the
destruction; catching the error preserves it.

### See also:

`all_inventory`, `environment`, `all_environment`
