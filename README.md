# BIT-SMASHER

[![Quicklisp](https://quickdocs.org/badge/bit-smasher.svg)](https://quickdocs.org/bit-smasher/)
[![CI](https://github.com/thephoeron/bit-smasher/actions/workflows/ci.yml/badge.svg)](https://github.com/thephoeron/bit-smasher/actions/workflows/ci.yml)
[![MIT License](https://img.shields.io/badge/license-MIT-blue.svg)](./LICENSE)

Common Lisp library for handling bit vectors, bit vector arithmetic, and type conversions.

Available in Quicklisp since its July 2014 release.

The [BIT-SMASHER User Manual](https://thephoeron.github.io/bit-smasher/) has a
[usage guide](https://thephoeron.github.io/bit-smasher/usage.html) and an
[API reference](https://thephoeron.github.io/bit-smasher/api-reference.html)
with an entry and a tested example for each of the 43 exported names. Its
sources are in [`docs/`](docs/index.md). It was written by Claude (Anthropic),
orchestrated by "the Phoeron" Colin J.E. Lupton, who maintains BIT-SMASHER.

### Installing

```lisp
(ql:quickload "bit-smasher")
```

For changes made since Quicklisp's last release, add
[Ultralisp](https://ultralisp.org/), which follows this repository, to
Quicklisp:

```lisp
(ql-dist:install-dist "http://dist.ultralisp.org/" :prompt nil)
```

In a new session, the same `ql:quickload` loads the latest version. Quicklisp
then takes any other library that Ultralisp has from there too. If you would
rather not, clone this repository into `~/quicklisp/local-projects/`, and the
same form loads your copy instead.

Its package is `bit-smasher`, with the nickname `bitsmash`. The examples below
run in a package that uses it:

```lisp
(defpackage #:my-bits (:use #:cl #:bit-smasher))
(in-package #:my-bits)
```

### Supported Platforms

Version 2.0.0 passes all 45 of its tests in continuous integration
(GitHub Actions, Ubuntu 24.04, x86-64, checked on 2026-12-28) on:

- SBCL 2.6.11 (binary release from sbcl.org)
- Clozure CL 1.14 (linuxx8664)
- ECL 26.3.27 (built from its release source)
- ABCL 1.9.2 (on OpenJDK 17.0.21.1)
- Clasp 3.0.1 (built from its release source)
- CLISP 2.49.93+ (Ubuntu's package, `1:2.49.20210628.gitde01f0f-3.1build3`,
  built from a Git snapshot; CLISP's last release, 2.49, is from 2010)
- CMUCL 21f (32-bit x86 binary release)

Only SBCL's result decides whether a CI run passes; each of the others shows
its own pass or fail. GCL is not tested, because Quicklisp does not support it.

Locally, 2.0.0 also *compiles without warning* and passes all tests on SBCL
2.6.11 (x86-64 Linux), as 1.1.0 did on ECL 21.2.1.

Release 1.0.4 was also reported to pass on 64-bit Clozure CL 1.12.1,
CLISP 2.49.92, ABCL 1.9.0 and Allegro CL 10.1, and to compile with warnings
on LispWorks 8.0.1; these have not been rechecked since. It did not
build on CLASP CL 1.0.0 or CMUCL 21d.

### Usage Notes and Limitations

This library was designed to complement the set of functions included in the
Common Lisp specification for handling bit-vectors, by adding relevant lookup,
conversion, arithmetic, measurement, and predicate functions.  For documentation
and tutorials on the bit-vector functions included in the Common Lisp standard,
please refer to:

* Common Lisp HyperSpec:
    * [accessor BIT, SBIT](http://www.lispworks.com/documentation/lw50/CLHS/Body/f_bt_sb.htm)
    * [function BIT-AND, etc...](http://www.lispworks.com/documentation/lw50/CLHS/Body/f_bt_and.htm)
    * [function BIT-VECTOR-P](http://www.lispworks.com/documentation/lw50/CLHS/Body/f_bt_vec.htm)
* Learn Lisp The Hard Way: [Chapter 1.25, Binary Streams, Octet-Vectors, and Bit-Vectors](https://github.com/thephoeron/LLTHW/blob/master/book/1-25-00-binary-octets-bits.md)
* BIT-SMASHER User Manual: [With Common Lisp's Bit Operators](https://thephoeron.github.io/bit-smasher/usage.html#with-common-lisps-bit-operators)

BIT-SMASHER only handles the set of non-negative integers.  As such, arithmetic
on bit-vectors may not always produce the results you expect&mdash;a difference
is given as its absolute value, without its sign. Quotients are whole numbers:
`bit/` and `bit-floor` round down, and `bit-ceiling` rounds up. Converting a
float, fraction or complex number signals a `type-error`. Negative integers are
not supported, except by `twos-complement-p`: they are not rejected, but what
they convert to is not specified (today, the low octets of their two's
complement).

Hexadecimal strings may be of any length and either case, and any character
that is not a hexadecimal digit signals a `type-error`. A string of odd length
converts to octets and integers as if it had a leading `0`. To a bit-vector, it
gives exactly four bits for each digit, without that `0`.

### Examples

The conversion functions allow you to convert universally between bit-vectors,
octet-vectors, hexadecimal strings, and non-negative integers.

```lisp
; universal type-casting style functions
(bits<- "F0") => #*11110000
(bits<- 240) => #*11110000
(int<- #*11110000) => 240

; manual conversions without type-checking
(hex->bits "F0") => #*11110000
(int->bits 10) => #*00001010
(octets->bits (int->octets 244)) => #*11110100
; etc., etc...
```

Octal strings have their own functions, `octal->int`, `int->octal` and so on,
because every other function reads a string as hexadecimal. `octal<-` turns any
kind of value into octal.

```lisp
(octal->int "17") => 15
(octal->bits "17") => #*001111
(int->octal 255) => "377"
(octal<- #*11111111) => "377"
(octal<- "17") => "27" ; the hexadecimal string "17" is 23
```

Bit-vectors made from integers, and the results of arithmetic, are zero-padded
to the next full byte. Those made from hexadecimal strings have four bits for
each digit.

```lisp
(bits<- 255) => #*11111111
(bits<- 256) => #*0000000100000000
(bits<- "F") => #*1111
```

Arithmetic on bit-vectors can be achieved through the functions `bit-sum`,
`bit-difference`, `bit-product`, `bit-quotient`, `bit-floor`, `bit-ceiling`,
`lshift`, and `rshift`.  There are also the shorthand functions, `bit+`, `bit-`,
`bit*`, `bit/`, `<<`, and `>>`.  As stated above, differences lose their
sign, and `bit/` rounds down and returns the remainder as its second value.  So,

```lisp
(bit- #*0000 #*0010) => #*00000010 ; +2, not -2
(bit/ 7 4) => #*00000001, #*00000011
(bit-ceiling 7 4) => #*00000010
```

The measurement functions `wide-bit-length` and `min-bit-length` tell you the
maximum and minimum number of bits needed to store a value, respectively.  They
operate on bit-vectors, octet-vectors, hexadecimal strings, and non-negative
integers.

```lisp
(wide-bit-length 256) => 16
(min-bit-length 256) => 9
```

There is also the measurement function `byte-length` that returns the total
number of bytes required to store an integer, bit-vector, or hexadecimal value;
or the actual length of byte vector or simple byte array.

```lisp
(byte-length "A0FF") => 2
(byte-length 65536) => 3
```

In addition to the built-in CL predicate function, `bit-vector-p`, BIT-SMASHER
adds the predicate function `twos-complement-p`. It tests whether a value fits a
[two's complement](https://en.wikipedia.org/wiki/Two%27s_complement) word of a
given width: in _N_ bits, the integers from `-2^(N-1)` to `2^(N-1)-1`. Without a
width, it uses the width of the value itself, which for an integer is the whole
bytes it fills. When a bit-vector, octet-vector or hex-string gives `NIL`, it
needs a leading zero before it can be read as signed.

```lisp
(twos-complement-p 127 8) => T
(twos-complement-p 255 8) => NIL
(twos-complement-p -128 8) => T ; negative integers work here, and only here
(twos-complement-p 255) => NIL ; 8 bits
(twos-complement-p 256) => T ; 16 bits
```

### Running the Tests

The tests use [cl-falsify](https://github.com/thephoeron/cl-falsify), which
`ql:quickload` fetches with them:

```lisp
(ql:quickload "bit-smasher-test")
(asdf:test-system "bit-smasher")
```

GitHub Actions runs them on seven implementations for every push and pull
request; see [.github/workflows/ci.yml](./.github/workflows/ci.yml).

### License

Copyright &copy; 2014&ndash;2026, "the Phoeron" Colin J.E. Lupton and the
Contributors. This project is released under the MIT License; please see
[bit-smasher/LICENSE](./LICENSE) for more information.
