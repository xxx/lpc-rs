# query_garbage_collection

`mapping query_garbage_collection(int id)`

Read the status of a [collection request](request_garbage_collection.md)
made by this object. Returns nil (0 in zero mode) for another object's
request, an uncommitted or unknown ID, or an expired result. The driver
retains the most recent 64 committed requests across all objects.

The mapping contains two fields.

* `state` is `"queued"`, `"running"`, `"succeeded"` or `"failed"`.
* `reclaimed` is the count of cells reclaimed by the successful pass,
  or zero otherwise. Several requests can report the same pass.

This query never starts a collection. A successful result includes the
allocator purge. Consult the driver log for failure details.
