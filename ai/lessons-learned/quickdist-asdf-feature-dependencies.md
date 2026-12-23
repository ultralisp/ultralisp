# Keep conditional ASDF dependencies out of the distribution index

Source projects are Quickdist and Ultralisp. See [Ultralisp #350](https://github.com/ultralisp/ultralisp/issues/350).

Quicklisp treats every dependency in a `systems.txt` row as required. If a
builder exports a dependency such as `(:feature :miser "miser-gray")` as a
plain system name, Quicklisp tries to resolve it even on SBCL.

Keep the condition in the ASDF system definition and omit it when generating
the shared index. ASDF evaluates the condition in the Lisp that loads the
system.

```lisp
;; In the dependency normalization CASE in Quickdist.
(:feature nil)
```

For offline bundles, include any conditional systems needed on the target
implementation explicitly. After deploying a Quickdist change, force a new
check of the affected project so Ultralisp collects fresh metadata before it
publishes the next snapshot.

```lisp
(ultralisp/dev:run-check "sharplispers/ironclad")
```
