# Name local callbacks for readable backtraces

**Source project** — Reblocks, `wrap-persistent-session`.

The middleware returns a closure and passes another closure to the session
lock. When both use anonymous lambdas, backtrace frames can be hard to
distinguish during request debugging.

Use `flet` to name local middleware, callbacks, and thunks that are useful
to recognize in a backtrace. Pass or return each function with `#'`.
The functions still close over the same lexical variables.

```lisp
(defun wrap-persistent-session (app store)
  (flet ((persistent-session-middleware (env)
           (let ((session-id (request-session-id env)))
             (flet ((persistent-session-thunk ()
                      (funcall app env)))
               (call-with-persistent-session-lock
                store session-id #'persistent-session-thunk)))))
    #'persistent-session-middleware))
```

In SBCL, a visible frame can then identify
`(FLET PERSISTENT-SESSION-THUNK :IN WRAP-PERSISTENT-SESSION)`.
Compiler optimizations can still omit frames.
