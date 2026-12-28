# Usage Guide

This page explains how BIT-SMASHER's functions work together, and where their
results may surprise you. The [API reference](api-reference.md) has an entry
for each function.

| Section | Covers |
|---|---|
| [The Four Representations](#the-four-representations) | What the library reads and returns |
| [Converting](#converting) | The general functions and the direct ones |
| [Widths and Leading Zeros](#widths-and-leading-zeros) | How wide each result is, and what zero converts to |
| [Octal Strings](#octal-strings) | Converting to and from octal |
| [Arithmetic](#arithmetic) | Sums, differences, products, quotients and shifts |
| [Measuring](#measuring) | Lengths in bits and bytes, and the two's complement test |
| [With Common Lisp's Bit Operators](#with-common-lisps-bit-operators) | Padding bit-vectors to the same width |
| [Limits](#limits) | What the library doesn't handle or check |

The examples run in order in the package `my-bits` of the
[front page](index.md), and give what is shown on SBCL 2.6.11.

---

## The Four Representations

The library works on non-negative integers, written in any of four ways. Here
is 240 in each:

| Representation | Lisp type | 240 |
|---|---|---|
| Integer | `integer` | `240` |
| Bit-vector | `bit-vector` | `#*11110000` |
| Octet-vector | `(vector (unsigned-byte 8))` | `#(240)` |
| Hexadecimal string | `string` | `"f0"` |

The most significant bit, octet or digit always comes first.

**Hexadecimal strings** hold only the digits `0` to `9`, `a` to `f` and `A` to
`F`, in either case, and can be of any length. A prefix such as `0x`, a space or any
other character signals a `type-error` when the string is converted.
[Octal strings](#octal-strings) have functions of their own: everywhere else, a
string is hexadecimal.

**Octet-vectors** must have the element type `(unsigned-byte 8)`. A vector
written as `#(1 2)` in source code is a general vector, not an octet-vector,
though both print the same. Make one with `make-array`, or convert a
hexadecimal string:

```lisp
(int<- (make-array 2 :element-type '(unsigned-byte 8)
                     :initial-contents '(1 2)))
;; => 258
(octets<- "0102")
;; => #(1 2)
(int<- #(1 2))
;; signals type-error
```

Vectors and strings don't have to be simple: adjustable ones, and ones with a
fill pointer, work too.

## Converting

**The general functions** are `bits<-`, `octets<-`, `hex<-` and `int<-`. Each
takes a value in any of the four representations and returns it in the one it
is named after, so you don't need to know which one you were given:

```lisp
(bits<- 240)
;; => #*11110000
(bits<- "F0")
;; => #*11110000
(octets<- #*11110000)
;; => #(240)
(hex<- 240)
;; => "f0"
(int<- "F0")
;; => 240
```

**The direct functions** each go from one representation to another, and
their names say which: `hex->bits`, `int->octets` and so on. Use them when you
know what you have:

```lisp
(hex->bits "F0")
;; => #*11110000
(octets->int (int->octets 244))
;; => 244
```

The direct functions leave the check of their argument's type to the Lisp, so
what happens with an argument of another type depends on the Lisp and its
`safety` setting. The general functions always check, and signal a
`type-error` for anything outside the four representations.

**The number of bits comes back too.** `bits->int`, and `int<-` when given a
bit-vector, return the vector's length as a second value:

```lisp
(int<- #*00001111)
;; => 15, 8
```

## Widths and Leading Zeros

An integer has no width, but the other three representations do, and
`#*00001111` and `#*1111` are different vectors for the same number. These are
the rules for what you get.

**From an integer,** the result is the fewest whole octets that hold it, so a
bit-vector's length is a multiple of 8 and a hexadecimal string's is even:

```lisp
(bits<- 255)
;; => #*11111111
(bits<- 256)
;; => #*0000000100000000
(hex<- 10)
;; => "0a"
```

**From a hexadecimal string or an octet-vector,** leading zeros are kept. Each
digit gives four bits and each octet gives eight:

```lisp
(bits<- "00ff")
;; => #*0000000011111111
(hex<- (octets<- "00ff"))
;; => "00ff"
```

A string with an odd number of digits is read as if it had a leading `0`,
except when it becomes a bit-vector, which is then not padded to a whole
octet:

```lisp
(octets<- "abc")
;; => #(10 188)
(bits<- "abc")
;; => #*101010111100
```

**From a bit-vector,** leading zeros are dropped. The octets are the fewest
that hold the value, and the hexadecimal string has no padding at all. It is
also in upper case, where strings made from integers and octet-vectors are in
lower case:

```lisp
(octets<- #*0000000000001111)
;; => #(15)
(hex<- #*0000000000001111)
;; => "F"
(hex<- 15)
;; => "0f"
```

Compare values as integers rather than as strings, or convert through octets
when you need two digits for each:

```lisp
(= (int<- "0f") (int<- "F"))
;; => T
(hex<- (octets<- #*00001111))
;; => "0f"
```

**To its own representation,** a general function returns its argument itself,
not a copy, with its width unchanged:

```lisp
(bits<- #*101)
;; => #*101
```

**Zero** is one octet when the general functions convert the integer 0, and
nothing at all when the direct ones do. A bit-vector of zeros also converts to
no octets:

```lisp
(bits<- 0)
;; => #*00000000
(int->bits 0)
;; => #*
(octets<- 0)
;; => #(0)
(octets<- #*00000000)
;; => #()
```

An empty vector or string has the value 0.

## Octal Strings

Common Lisp reads and prints integers in octal, with `#o17`, `~O` and
`:radix 8`. BIT-SMASHER converts between strings of octal digits and its four
representations. An octal string holds only the digits `0` to `7`, and can be of
any length:

```lisp
(int->octal 255)
;; => "377"
(bits->octal #*00001111)
;; => "17"
(octal->int "17")
;; => 15
(octal->hex "377")
;; => "ff"
```

**A string alone doesn't show which base it is in,** so only the functions
whose names start with `octal->` read octal. `octal<-` converts any of the four
representations to octal, and it reads a string as hexadecimal, as the other
general functions do. To use an octal string with the rest of the library,
convert it first:

```lisp
(octal<- "17")
;; => "27"
(int<- "17")
;; => 23
(bit+ (octal->int "17") 1)
;; => #*00010000
```

**Widths:** `octal->bits` gives three bits for each digit, leading zeros
included. Octal digits don't line up with octets, so `octal->octets` and
`octal->hex` go by the value and drop leading zeros. The functions that make
octal strings give no leading zeros, and `"0"` for zero:

```lisp
(octal->bits "017")
;; => #*000001111
(octal->octets "000377")
;; => #(255)
(octets->octal (octets<- "0001"))
;; => "1"
```

**Checking:** any character but an octal digit signals a `type-error`, as do
the spaces and the sign that `parse-integer` accepts:

```lisp
(parse-integer " +17 " :radix 8)
;; => 15, 5
(octal->int " +17 ")
;; signals type-error
```

## Arithmetic

The arithmetic functions take values in any of the four representations, mixed
as you like, and return a bit-vector. Each works on the integer values, so the
widths of the arguments don't matter, and the result is as wide as
`bits<-` makes that integer:

```lisp
(bit+ #*1111 "01" 240)
;; => #*0000000100000000
(bit* #*10 3)
;; => #*00000110
```

Six of them have a shorter name for the same function:

| Function | Short name | Returns |
|---|---|---|
| `bit-sum` | `bit+` | The sum of any number of values |
| `bit-difference` | `bit-` | The first value less the others, without its sign |
| `bit-product` | `bit*` | The product of any number of values |
| `bit-quotient` | `bit/` | The first value divided by the others, rounded down, and the remainder |
| `bit-floor` | | The quotient rounded down, alone |
| `bit-ceiling` | | The quotient rounded up |
| `lshift` | `<<` | A value shifted left |
| `rshift` | `>>` | A value shifted right |

**Differences have no sign.** A bit-vector can't hold one, so `bit-` returns
the absolute value of the result. Subtract in one call rather than in steps,
because a step that goes below zero loses its sign:

```lisp
(bit- 2 4)
;; => #*00000010
(bit- 2 4 1)
;; => #*00000011
(bit- (bit- 2 4) 1)
;; => #*00000001
```

When the sign matters, subtract the integers:

```lisp
(- (int<- #*0010) (int<- #*0100))
;; => -2
```

**Division** by several values divides by their product. `bit/` returns the
quotient and the remainder, as `floor` does; `bit-floor` and `bit-ceiling`
return only the rounded quotient. A divisor of zero signals a
`division-by-zero` error:

```lisp
(bit/ 7 4)
;; => #*00000001, #*00000011
(bit-floor 7 4)
;; => #*00000001
(bit-ceiling 7 4)
;; => #*00000010
(bit/ 7 0)
;; signals division-by-zero
```

With one argument, the three divide 1 by it, as `/` does.

**Shifts** aren't limited to a width. A left shift grows the result as far as
it needs to, and never drops a bit off the end; a right shift drops the low
bits:

```lisp
(<< #*11111111 4)
;; => #*0000111111110000
(>> #*11111111 4)
;; => #*00001111
```

To keep a shift inside a word, cut the result to size with `ldb`:

```lisp
(bits<- (ldb (byte 8 0) (int<- (<< #*11111111 4))))
;; => #*11110000
```

## Measuring

Three functions measure a value in any of the four representations:

- `min-bit-length` counts the bits from the highest 1 down, as
  `integer-length` does.
- `wide-bit-length` gives the length of the bit-vector that the library makes
  for the value.
- `byte-length` gives the number of octets.

```lisp
(min-bit-length 256)
;; => 9
(wide-bit-length 256)
;; => 16
(byte-length 256)
;; => 2
```

They treat leading zeros differently. `min-bit-length` ignores them in every
representation. The other two count the ones in hexadecimal strings and
octet-vectors, and ignore the ones in bit-vectors; for a bit-vector's own
length, use `length`:

```lisp
(list (min-bit-length "0001") (wide-bit-length "0001") (byte-length "0001"))
;; => (1 16 2)
(list (min-bit-length #*0000000000000001)
      (wide-bit-length #*0000000000000001)
      (byte-length #*0000000000000001))
;; => (1 8 1)
```

### Two's Complement

`twos-complement-p` tests whether a value fits a
[two's complement](https://en.wikipedia.org/wiki/Two%27s_complement) word of a
given width in bits. The first bit of such a word is its sign, so 8 bits hold
the integers from -128 to 127. This is the one function in the library that
takes negative integers:

```lisp
(mapcar (lambda (n) (twos-complement-p n 8)) '(127 128 -128 -129))
;; => (T NIL T NIL)
```

Without a width, it uses the value's own: a bit-vector's length, eight bits for
each octet, four for each hexadecimal digit, and for an integer the whole octets
it fills. Bit-vectors, octet-vectors and hexadecimal strings are read as
non-negative, as everywhere in the library, so for them the test is whether the
first bit is 0. When it isn't, a program that reads the data as signed would see a
negative number, and the data needs a leading zero first:

```lisp
(twos-complement-p "FF")
;; => NIL
(twos-complement-p "00FF")
;; => T
(twos-complement-p 255)
;; => NIL
(twos-complement-p 256)
;; => T
```

## With Common Lisp's Bit Operators

BIT-SMASHER adds to the bit-vector functions that Common Lisp has, such as
[`bit`](https://www.lispworks.com/documentation/HyperSpec/Body/f_bt_sb.htm),
[`bit-and`, `bit-ior`, `bit-xor`](https://www.lispworks.com/documentation/HyperSpec/Body/f_bt_and.htm)
and [`bit-vector-p`](https://www.lispworks.com/documentation/HyperSpec/Body/f_bt_vec.htm),
and its results can be passed to them.

Common Lisp's logical operators need bit-vectors of the same length, and two
values converted with `bits<-` may differ in length. Pad the shorter one with
leading zeros first:

```lisp
(defun pad-bits (bits width)
  "Return a copy of the bit-vector BITS with leading zeros up to WIDTH bits."
  (replace (make-array width :element-type 'bit :initial-element 0)
           bits
           :start1 (- width (length bits))))
;; => PAD-BITS
(pad-bits (bits<- 255) 16)
;; => #*0000000011111111
(bit-and (bits<- 511) (pad-bits (bits<- 240) 16))
;; => #*0000000011110000
```

## Limits

- **Non-negative integers only.** Floats, fractions and complex numbers signal
  a `type-error`. Negative integers aren't rejected, but what they convert to
  isn't specified, so check for them first. `twos-complement-p` alone accepts
  them.
- **A string is hexadecimal,** except to the functions whose names start with
  `octal->`. `"17"` is 23 to all the others, with no sign that octal was meant.
- **A result can be the argument itself.** Copy it with `copy-seq` before
  changing it in place, because a general function returns an argument that is
  already in its representation:

  ```lisp
  (let ((bits (bits<- 5)))
    (eq bits (bits<- bits)))
  ;; => T
  ```

---

Copyright &copy; 2014&ndash;2026, "the Phoeron" Colin J.E. Lupton and the Contributors. Released under the MIT License.

Back to the [BIT-SMASHER User Manual](index.md)
