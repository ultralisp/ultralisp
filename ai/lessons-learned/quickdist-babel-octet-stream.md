# Use an octet stream when reading archive contents

Source projects: Ultralisp and Quickdist.

Quickdist captures the contents extracted by `tar` with `babel-streams:with-output-to-sequence`. With the default options, Babel resets its output buffer by passing `:default` as the element type to `make-array`. SBCL 2.6.10 signals an error because `:default` is not a Common Lisp type specifier.

When the program output is binary, declare its element type explicitly. This keeps both the initial buffer and its replacement specialized for bytes.

```lisp
(babel-streams:with-output-to-sequence (buffer :element-type '(unsigned-byte 8))
  (tar (list "-xOf" path) :output buffer))
```
