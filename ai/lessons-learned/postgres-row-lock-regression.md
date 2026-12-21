# Testing a PostgreSQL row lock across two connections

Source project: Ultralisp, `t/pipeline.lisp`.

When a failure handler opens a second connection and updates a row changed by the first transaction, it can wait for the caller's own transaction. `ROLLBACK TO SAVEPOINT` preserves locks acquired before the savepoint. Ultralisp's `with-test-db` reuses one connection inside the test, so it hides this conflict.

Commit the fixture in a dedicated schema and use separate connections for the operation and its failure handler. Set a short PostgreSQL lock timeout on the second connection to bound the test when the bug is present.

```lisp
(mito:execute-sql "SET lock_timeout TO '500ms'")
```

After the operation, read the check on a fresh connection and assert that the failure was persisted.

In `perform-remotely`, carry the failure data out of the per-check `with-connection` with a non-local exit. The exit rolls back any commands already applied in that transaction. Call `update-check-as-failed2` after the exit so its separate connection can acquire the row lock.
