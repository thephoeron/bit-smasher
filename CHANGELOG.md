# Changelog

All notable changes to BIT-SMASHER are recorded here. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and the project
uses [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [2.0.0] - 2026-12-28

A major version, because `twos-complement-p` gives different answers. Nothing
else that worked as documented has changed.

### Added
- A user manual in `docs/`: a front page, a usage guide and an API reference
  with an entry and a tested example for each exported name. The README links
  to it, and the site uses the Minimal theme.
- Conversions to and from octal, as strings of octal digits: `octal<-`,
  `octal->int`, `octal->bits`, `octal->octets`, `octal->hex`, `int->octal`,
  `bits->octal`, `octets->octal` and `hex->octal`. The system's description
  already listed octals, but no version had them. The other functions still read
  a string as hexadecimal. A program that uses the package and defines one of
  these names itself now redefines the library's function.
- Docstrings for both packages, the type `hex-char`, the variable `*bit-map*` and
  four variables of the tests, which had none.

### Changed
- **Breaking:** `twos-complement-p` now tests whether a value fits a two's
  complement word, which in _N_ bits holds the integers from `-2^(N-1)` to
  `2^(N-1)-1`. Until now it tested whether the value's `min-bit-length` was
  even, so many of its answers change: `(twos-complement-p 255)` was `T` and is
  now `NIL`, and `(twos-complement-p 256)` was `NIL` and is now `T`. To keep the
  old test, call `(evenp (min-bit-length n))`.
- `twos-complement-p` takes the width of the word in bits as an optional second
  argument. Without it, the width is the value's own: a bit-vector's length, 8
  bits for each octet, 4 for each hexadecimal digit, and whole octets for an
  integer. It accepts negative integers, which the other functions still don't
  support.

### Fixed
- `hex<-` returned any string as it was, so `(hex<- "xyz")` gave `"xyz"`. A
  string with a character that is not a hexadecimal digit now signals a
  `type-error`, as the README says and as every other conversion does. Good
  strings still come back as they are, not copied.
- The README said that every bit-vector is padded to a full byte, that
  hexadecimal strings of odd length always read as if they had a leading `0`,
  and that all arithmetic rounds up. `hex->bits` and `bits<-` give four bits for
  each digit of a string, and `bit/` and `bit-floor` round down. The code was as
  intended, and has not changed.
- Docstrings that disagreed with the code. The arithmetic functions said that
  they round up, `wide-bit-length` that it gives the most bits a value can need,
  and `byte-length` that it gives the bytes a value requires, though it counts
  leading zeros. The conversions' docstrings now also give the case, padding and
  secondary values of what they return.
- On ABCL, the six short names, such as `bit+`, had no docstring, and making them
  dropped the docstring of the function they name. Both names now have it.
- Continuous integration retries a download when the server resets the
  connection, as abcl.org often did.

## [1.1.1] - 2026-12-23

### Fixed
- The system definitions gave gitlab.common-lisp.net as the source
  repository and bug tracker, but development is on GitHub. `:source-control`
  and `:bug-tracker` now point there, and `:homepage` and the README's
  documentation link point to the GitHub Pages site. No code has changed.

## [1.1.0] - 2026-12-14

### Added
- Hexadecimal strings of odd length now convert to octets and integers,
  read as if they had a leading `0`: `(int<- "F")` is 15 and
  `(hex->octets "abc")` is `#(10 188)`. In 1.0.4 these signalled an index
  error, although `hex->bits` already accepted them.
- `int<-`, `octets->int` and the functions built on them accept any vector
  of `(unsigned-byte 8)`, simple or not. In 1.0.4 an adjustable octet-vector
  signalled a `type-error` from `int<-` though `hex<-` accepted it.
- Docstrings for `hex<-`, `octets<-`, `int<-` and `bits<-`.

### Fixed
- A character that is not a hexadecimal digit now signals a `type-error`
  from every hex-string conversion, at any `safety`. In 1.0.4 the check
  rested on a type declaration under `(safety 0)`: on ECL 21.2.1
  `(int<- "zz")` returned 115, `(int<- "0x1F")` returned 16671, and
  `(bits<- "g")` read past the end of an internal table and crashed the
  image; SBCL 2.6.11 read past it too for some non-ASCII characters.
- `bits->int` (and `int<-` of a bit-vector) now reads the bits in one pass.
  The 1.0.4 version summed one shifted bignum per bit. Results are unchanged.
- `bit-quotient` (`bit/`) now returns the remainder of the division as its
  second value. In 1.0.4 that value was 1 for any inexact division, so
  `(bit/ 7 4)` gave `#*00000001` twice; it now gives `#*00000001` and
  `#*00000011`. The quotient is unchanged. This corrects wrong behaviour;
  code that relied on the old second value as a "was it exact" flag should
  test the remainder for zero instead. With no arguments `bit/` signals a
  `program-error` when called, as `/` does, rather than from its body.
- The type declaration in `hex->bits` now sits on the function's own
  parameter. ECL warned four times about a declaration for an unbound
  variable; it now compiles without warnings, as SBCL does.

### Changed
- The `bit-smasher` package no longer uses `cl-user`, and no longer
  shadowing-imports `null` from it; it uses only `cl`.
- `bit-smasher.asd` and `bit-smasher-test.asd` no longer define packages of
  their own.
- The test suite moved from Prove to
  [cl-falsify](https://github.com/thephoeron/cl-falsify): 31 tests, about
  3,000 trials, covering every check of the Prove suite (but its
  arithmetic sanity checks) plus round trips against `parse-integer`, `floor`,
  `format` and `ash` over drawn integers of up to 256 bits.
  `(asdf:test-system :bit-smasher)` runs it.
- Continuous integration moved to GitHub Actions: `.github/workflows/ci.yml`
  runs the test suite for every push and pull request in one job per
  implementation: SBCL 2.6.11 (the sbcl.org binary, checked against its
  signed checksum list), Clozure CL 1.14, ECL 26.3.27 and Clasp 3.0.1 (built
  from their release sources and cached), ABCL 1.9.2, CLISP (Ubuntu's
  package) and CMUCL 21f. Only SBCL's job decides whether a run passes; the
  others show their own results. Release downloads are checked against
  pinned SHA-256 hashes, dependencies come through Quicklisp, and cl-falsify
  from its GitHub repository. The dead `.travis.yml` and `circle.yml`, which
  still ran Prove, are removed. CI runs only when a `.lisp` or `.asd` file
  or the CI itself changes, or when started by hand.

### Known issues
- `bits->hex` returns uppercase hex with no padding (`"F"`), while
  `int->hex` returns lowercase hex padded to whole octets (`"0f"`).
- A bit-vector of zeros converts to no octets, so its `byte-length` is 0,
  where the integer 0 gives `#(0)` and 1.

## [1.0.4] - 2022-07-08

Last release before this changelog was started.
