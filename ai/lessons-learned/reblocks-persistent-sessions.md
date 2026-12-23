# Test persistent Reblocks sessions with a fresh middleware instance

**Source project** — Ultralisp and Reblocks.

Reblocks keeps pages, widgets and action closures in memory. A test that sends the browser cookie back to the same middleware instance can pass even when a fresh process loses the login. Page cleanup can expose the same failure when it discards the in-memory session.

Create two middleware instances with the same persistent store and carry the cookie from the first instance to the second. Assert that the restarted application receives the stored value and has no access to the first instance's action closure.

```lisp
(let ((before (reblocks/session:make-session-middleware :persistent-store store))
      (after (reblocks/session:make-session-middleware :persistent-store store)))
  ;; Send the login request through BEFORE and reuse its cookie with AFTER.
  (values (funcall before app)
          (funcall after app)))
```
