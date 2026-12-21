# request_garbage_collection

`int request_garbage_collection()`

Ask the driver to collect unreachable cells and purge unused dirty pages
from jemalloc. The master must allow
[`valid_garbage_collection(caller, program)`](../apply/master/valid_garbage_collection.md)
or the request raises a permission error.

The positive return value identifies the request. The driver queues it
only after the calling transaction commits. Aborted attempts leave no
request, and retries can leave gaps in IDs. Requests waiting together
can share a pass. A request committed during a pass waits for the next one.

The driver waits for a quiet moment, retrying a busy collector up to 20
times at 100 ms intervals. A refused or failed pass or a failed purge
marks the request failed. A successful purge does not guarantee a particular
decrease in resident memory. Periodic passes keep their configured interval
and skip the explicit purge. Explicit requests also work with GC_INTERVAL=0.

Save the ID and check [`query_garbage_collection(id)`](query_garbage_collection.md)
from the same object in a later task. For a memory limit decision, recheck
[`query_resident_memory()`](query_resident_memory.md) after completion and
bound the wait in case the result expires.
