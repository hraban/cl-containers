# cl-containers
Containers Library for Common Lisp

## Ring buffers

`(make-ring-buffer capacity)` makes a bounded FIFO queue. Inserting into a full
buffer discards the oldest element. Pass a true second argument to visit the
same stored elements newest first. For example, after inserting `a`, `nil`,
and `b` into a FIFO buffer of capacity two, `container->list` returns `(nil b)`.

`item-at` and `delete-item-at` use indices modulo the current size in the
buffer's traversal order. `delete-item-at` returns the removed element, or
`nil` for an empty buffer.
