# BIT-SMASHER User Manual

BIT-SMASHER is a Common Lisp library for bit-vectors. It converts between
bit-vectors, octet-vectors, hexadecimal strings and non-negative integers,
does arithmetic on any mix of the four, and measures how many bits or bytes
a value needs. It also converts each of the four to octal strings and back.

```lisp
(bits<- "F0")
;; => #*11110000
(bit+ "F0" 15)
;; => #*11111111
(byte-length 65536)
;; => 3
```

| Page | Covers |
|---|---|
| [Usage Guide](usage.md) | The four representations, converting between them, widths and leading zeros, octal strings, arithmetic, measuring, working with Common Lisp's own bit operators, and the limits |
| [API Reference](api-reference.md) | An entry for each of the 43 exported names, with a tested example; an alias shares its function's entry |

## Installing

BIT-SMASHER is in [Quicklisp](https://www.quicklisp.org/beta/):

```lisp
(ql:quickload "bit-smasher")
```

Quicklisp's dist of 2026-12-26 ships version 1.1.1. This manual describes
version 2.0.0; until a Quicklisp dist has it, the
[README](https://github.com/thephoeron/bit-smasher#installing) says how to get it
from Ultralisp or from a clone. The README also lists the Lisps the library is
tested on. In 1.1.1, `twos-complement-p` takes one argument and tests something
else, `hex<-` doesn't check a string, and there are no octal conversions; the
[changelog](https://github.com/thephoeron/bit-smasher/blob/master/CHANGELOG.md)
has the details.

The package is `bit-smasher`, with the nickname `bitsmash`. The examples run
in a package that uses it:

```lisp
(defpackage #:my-bits
  (:use #:cl #:bit-smasher))
(in-package #:my-bits)
```

Conventions used on every page:

- `;; =>` gives the values of the form above it, separated by commas, and
  `;; signals` gives the type of the condition the form above it signals.
- Each page's examples run in order in a fresh image, in the package
  `my-bits` above, and give what is shown on SBCL 2.6.11.
- An *octet* is an 8-bit byte, and an *octet-vector* is a vector whose
  element type is `(unsigned-byte 8)`.

## Authors

BIT-SMASHER is written and maintained by
["the Phoeron" Colin J.E. Lupton](https://github.com/thephoeron), with
[contributions from others](https://github.com/thephoeron/bit-smasher/graphs/contributors).
Its hexadecimal and octet routines are adapted from
[Ironclad](https://github.com/sharplispers/ironclad), by Nathan Froyd.

This manual was written by Claude (Anthropic), orchestrated by
"the Phoeron" Colin J.E. Lupton.

---

Copyright &copy; 2014&ndash;2026, "the Phoeron" Colin J.E. Lupton and the Contributors. Released under the MIT License; see [`LICENSE`](https://github.com/thephoeron/bit-smasher/blob/master/LICENSE).

Back to [//thephoeron.github.io/](https://thephoeron.github.io/)
