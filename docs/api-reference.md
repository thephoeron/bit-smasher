# API Reference

Every name the `bit-smasher` package exports has an entry on this page: 43
names for 37 functions, since six have a shorter alias. An alias is the same
function under another name, and shares its entry. All of them are ordinary
functions, so they can be passed to `mapcar`, `reduce` and the like.

Unless an entry says otherwise, an argument named VALUE, VALUES, NUMBER or
MORE is a non-negative integer, a bit-vector, an octet-vector or a
hexadecimal string, and an argument of any other type signals a `type-error`.
So does a string with a character that isn't a hexadecimal digit. The
[usage guide](usage.md) explains the four representations, the width of each
result, and the limits.

The examples run in order in the package `my-bits` of the
[front page](index.md), and give what is shown on SBCL 2.6.11.

| Section | Entries |
|---|---|
| [General Conversions](#general-conversions) | `bits<-`, `octets<-`, `hex<-`, `int<-`, `octal<-` |
| [Conversions from Hexadecimal Strings](#conversions-from-hexadecimal-strings) | `hex->bits`, `hex->octets`, `hex->int` |
| [Conversions from Octet-Vectors](#conversions-from-octet-vectors) | `octets->bits`, `octets->hex`, `octets->int` |
| [Conversions from Integers](#conversions-from-integers) | `int->bits`, `int->octets`, `int->hex` |
| [Conversions from Bit-Vectors](#conversions-from-bit-vectors) | `bits->hex`, `bits->octets`, `bits->int` |
| [Conversions from Octal Strings](#conversions-from-octal-strings) | `octal->bits`, `octal->octets`, `octal->int`, `octal->hex` |
| [Conversions to Octal Strings](#conversions-to-octal-strings) | `int->octal`, `bits->octal`, `octets->octal`, `hex->octal` |
| [Arithmetic](#arithmetic) | `bit-sum`, `bit+`, `bit-difference`, `bit-`, `bit-product`, `bit*`, `bit-quotient`, `bit/`, `bit-floor`, `bit-ceiling` |
| [Shifts](#shifts) | `lshift`, `<<`, `rshift`, `>>` |
| [Measurement](#measurement) | `byte-length`, `wide-bit-length`, `min-bit-length`, `twos-complement-p` |

---

## General Conversions

The first four return an argument that is already in their representation as it
is, not as a copy. All five read a string as hexadecimal.

### `bits<-`

**Syntax:** `(bits<- value)`

Returns VALUE as a bit-vector. An integer gives the fewest whole octets that
hold it, and 0 gives `#*00000000`. An octet-vector gives eight bits for each
octet, and a hexadecimal string four bits for each digit.

```lisp
(bits<- 256)
;; => #*0000000100000000
(bits<- "F")
;; => #*1111
```

### `octets<-`

**Syntax:** `(octets<- value)`

Returns VALUE as an octet-vector, most significant octet first. An integer or
a bit-vector gives the fewest octets that hold its value: 0 gives `#(0)`, but a
bit-vector of zeros gives `#()`. A hexadecimal string gives one octet for each
two digits, read as if it had a leading `0` when their number is odd.

```lisp
(octets<- 65535)
;; => #(255 255)
(octets<- "00abc")
;; => #(0 10 188)
```

### `hex<-`

**Syntax:** `(hex<- value)`

Returns VALUE as a hexadecimal string. An integer or an octet-vector gives two
lower-case digits for each octet, and 0 gives `"00"`. A bit-vector gives
upper-case digits with no leading zeros, or `"0"`. A string is returned as it
is, once its characters are checked.

```lisp
(hex<- 10)
;; => "0a"
(hex<- #*00001010)
;; => "A"
```

### `int<-`

**Syntax:** `(int<- value)`

Returns the integer that VALUE stands for. Empty vectors and strings give 0.
For a bit-vector, the second value is the number of bits in it.

```lisp
(int<- "ff")
;; => 255
(int<- #*00001010)
;; => 10, 8
```

### `octal<-`

**Syntax:** `(octal<- value)`

Returns VALUE as a string of octal digits with no leading zeros. A value of 0
gives `"0"`. A string is read as hexadecimal, not octal, and the result is always
a new string.

```lisp
(octal<- 255)
;; => "377"
(octal<- #*001111)
;; => "17"
(octal<- "17")
;; => "27"
```

---

## Conversions from Hexadecimal Strings

In this section, HEX is a string of hexadecimal digits in either case. These
functions signal a `type-error` for a character that isn't one. They don't
check that HEX is a string: what happens when it isn't depends on the Lisp and
its `safety` setting.

### `hex->bits`

**Syntax:** `(hex->bits hex)`

Returns a new bit-vector with four bits for each digit of HEX, leading zeros
included. A string of odd length isn't padded.

```lisp
(hex->bits "0F")
;; => #*00001111
(hex->bits "F")
;; => #*1111
```

### `hex->octets`

**Syntax:** `(hex->octets hex)`

Returns a new octet-vector with one octet for each two digits of HEX. A string
of odd length is read as if it had a leading `0`.

```lisp
(hex->octets "abc")
;; => #(10 188)
```

### `hex->int`

**Syntax:** `(hex->int hex)`

Returns the integer that HEX stands for.

```lisp
(hex->int "FF")
;; => 255
(hex->int "0xFF")
;; signals type-error
```

---

## Conversions from Octet-Vectors

In this section, OCTETS is a vector with the element type `(unsigned-byte 8)`,
most significant octet first. These functions don't check that it is one: what
happens with anything else, such as a general vector of small integers,
depends on the Lisp and its `safety` setting.

### `octets->bits`

**Syntax:** `(octets->bits octets)`

Returns a new bit-vector with eight bits for each octet.

```lisp
(octets->bits (octets<- "0102"))
;; => #*0000000100000010
```

### `octets->hex`

**Syntax:** `(octets->hex octets)`

Returns a new string with two lower-case hexadecimal digits for each octet.

```lisp
(octets->hex (octets<- 2748))
;; => "0abc"
```

### `octets->int`

**Syntax:** `(octets->int octets)`

Returns the integer that OCTETS stands for.

```lisp
(octets->int (octets<- "0102"))
;; => 258
```

---

## Conversions from Integers

In this section, INTEGER is a non-negative integer. These functions don't
check that it is one: what happens with anything else depends on the Lisp and
its `safety` setting. Unlike the general functions, all three give an empty
result for 0.

### `int->bits`

**Syntax:** `(int->bits integer)`

Returns a new bit-vector of the fewest whole octets that hold INTEGER.

```lisp
(int->bits 10)
;; => #*00001010
(int->bits 0)
;; => #*
```

### `int->octets`

**Syntax:** `(int->octets integer)`

Returns a new octet-vector of the fewest octets that hold INTEGER, most
significant octet first.

```lisp
(int->octets 256)
;; => #(1 0)
(int->octets 0)
;; => #()
```

### `int->hex`

**Syntax:** `(int->hex integer)`

Returns a new string with two lower-case hexadecimal digits for each octet of
INTEGER.

```lisp
(int->hex 256)
;; => "0100"
(int->hex 0)
;; => ""
```

---

## Conversions from Bit-Vectors

In this section, BITS is a bit-vector, most significant bit first. These
functions don't check that it is one: what happens with anything else depends
on the Lisp and its `safety` setting. All three convert the value, so leading
zeros in BITS don't change the result.

### `bits->hex`

**Syntax:** `(bits->hex bits)`

Returns the value of BITS as a string of upper-case hexadecimal digits with no
leading zeros. A value of 0 gives `"0"`.

```lisp
(bits->hex #*0000000011111111)
;; => "FF"
(bits->hex #*00001111)
;; => "F"
```

### `bits->octets`

**Syntax:** `(bits->octets bits)`

Returns a new octet-vector of the fewest octets that hold the value of BITS. A
value of 0 gives `#()`.

```lisp
(bits->octets #*0000000100000000)
;; => #(1 0)
(bits->octets #*00000000)
;; => #()
```

### `bits->int`

**Syntax:** `(bits->int bits)`

Returns the integer that BITS stands for, and the number of bits in it as a
second value.

```lisp
(bits->int #*00001111)
;; => 15, 8
```

---

## Conversions from Octal Strings

In this section, OCTAL is a string of octal digits, `0` to `7`. These functions
signal a `type-error` for any other character, spaces and signs included. They
don't check that OCTAL is a string: what happens when it isn't depends on the
Lisp and its `safety` setting. An empty string has the value 0.

### `octal->bits`

**Syntax:** `(octal->bits octal)`

Returns a new bit-vector with three bits for each digit of OCTAL, leading zeros
included.

```lisp
(octal->bits "17")
;; => #*001111
```

### `octal->octets`

**Syntax:** `(octal->octets octal)`

Returns a new octet-vector of the fewest octets that hold the value of OCTAL,
most significant octet first. A value of 0 gives `#()`.

```lisp
(octal->octets "400")
;; => #(1 0)
(octal->octets "000")
;; => #()
```

### `octal->int`

**Syntax:** `(octal->int octal)`

Returns the integer that OCTAL stands for.

```lisp
(octal->int "17")
;; => 15
(octal->int "18")
;; signals type-error
```

### `octal->hex`

**Syntax:** `(octal->hex octal)`

Returns a new hexadecimal string for the value of OCTAL, with two lower-case
digits for each of the octets that hold it. A value of 0 gives `"00"`.

```lisp
(octal->hex "377")
;; => "ff"
(octal->hex "17")
;; => "0f"
```

---

## Conversions to Octal Strings

Each returns a new string of octal digits with no leading zeros, or `"0"` for a
value of 0. What happens with an argument of another type depends on the Lisp and
its `safety` setting.

### `int->octal`

**Syntax:** `(int->octal integer)`

Returns the octal string for INTEGER, a non-negative integer.

```lisp
(int->octal 8)
;; => "10"
```

### `bits->octal`

**Syntax:** `(bits->octal bits)`

Returns the octal string for the value of the bit-vector BITS.

```lisp
(bits->octal #*11111111)
;; => "377"
```

### `octets->octal`

**Syntax:** `(octets->octal octets)`

Returns the octal string for the value of the octet-vector OCTETS.

```lisp
(octets->octal (octets<- "0100"))
;; => "400"
```

### `hex->octal`

**Syntax:** `(hex->octal hex)`

Returns the octal string for the value of the hexadecimal string HEX. Signals a
`type-error` for a character that isn't a hexadecimal digit.

```lisp
(hex->octal "FF")
;; => "377"
```

---

## Arithmetic

These functions work on the integer values of their arguments and return a
bit-vector, as `bits<-` makes it from an integer: the fewest whole octets that
hold the result.

### `bit-sum`, `bit+`

**Syntax:** `(bit-sum &rest values)`, `(bit+ &rest values)`

Returns the sum of VALUES. With none, returns the bit-vector for 0.

```lisp
(bit+ #*11111111 1)
;; => #*0000000100000000
(bit-sum 1 "02" #*11)
;; => #*00000110
```

### `bit-difference`, `bit-`

**Syntax:** `(bit-difference &rest values)`, `(bit- &rest values)`

Returns the first of VALUES less all the others, as an absolute value: the sign
is lost. With one value, returns that value. With none, signals a
`program-error`, as `-` does.

```lisp
(bit- 5 3)
;; => #*00000010
(bit- 3 5)
;; => #*00000010
(bit-difference 10 2 3)
;; => #*00000101
```

### `bit-product`, `bit*`

**Syntax:** `(bit-product &rest values)`, `(bit* &rest values)`

Returns the product of VALUES. With none, returns the bit-vector for 1.

```lisp
(bit* 16 16)
;; => #*0000000100000000
(bit-product 2 "03" #*100)
;; => #*00011000
```

### `bit-quotient`, `bit/`

**Syntax:** `(bit-quotient number &rest more)`, `(bit/ number &rest more)`

Divides NUMBER by the product of MORE. Returns two values, both bit-vectors:
the quotient, rounded down, and the remainder. With NUMBER alone, divides 1 by
it. Signals a `division-by-zero` error when the divisor is 0.

```lisp
(bit/ 17 5)
;; => #*00000011, #*00000010
(bit-quotient 17 2 3)
;; => #*00000010, #*00000101
```

### `bit-floor`

**Syntax:** `(bit-floor &rest values)`

Returns the first of VALUES divided by all the others, rounded down, as one
value. With one value, divides 1 by it; with none, signals a `program-error`.
Signals a `division-by-zero` error when a divisor is 0.

```lisp
(bit-floor 17 5)
;; => #*00000011
```

### `bit-ceiling`

**Syntax:** `(bit-ceiling &rest values)`

Returns the first of VALUES divided by all the others, rounded up, as one
value. With one value, divides 1 by it; with none, signals a `program-error`.
Signals a `division-by-zero` error when a divisor is 0.

```lisp
(bit-ceiling 17 5)
;; => #*00000100
```

---

## Shifts

COUNT is an integer. A negative COUNT shifts the other way, as it does for
`ash`.

### `lshift`, `<<`

**Syntax:** `(lshift value count)`, `(<< value count)`

Returns the bit-vector for VALUE shifted left by COUNT bits: VALUE times 2 to
the power COUNT. The result grows to hold every bit.

```lisp
(<< 1 8)
;; => #*0000000100000000
(lshift #*1111 2)
;; => #*00111100
```

### `rshift`, `>>`

**Syntax:** `(rshift value count)`, `(>> value count)`

Returns the bit-vector for VALUE shifted right by COUNT bits, dropping the low
COUNT bits.

```lisp
(>> 256 8)
;; => #*00000001
(rshift "FF" 4)
;; => #*00001111
```

---

## Measurement

### `byte-length`

**Syntax:** `(byte-length value)`

Returns the number of octets in the octet-vector that `octets<-` makes for
VALUE. Leading zeros count in an octet-vector or a hexadecimal string, and not
in a bit-vector. The integer 0 gives 1, and a bit-vector of zeros gives 0.

```lisp
(byte-length "A0FF")
;; => 2
(byte-length 65536)
;; => 3
(list (byte-length 0) (byte-length #*00000000))
;; => (1 0)
```

### `wide-bit-length`

**Syntax:** `(wide-bit-length value)`

Returns the number of bits in the bit-vector that the library makes for VALUE.
An integer, or a bit-vector's value, counts in whole octets, and 0 gives 8. An
octet-vector counts eight bits for each octet, and a hexadecimal string four
for each digit.

```lisp
(wide-bit-length 256)
;; => 16
(wide-bit-length "ABC")
;; => 12
(wide-bit-length #*1)
;; => 8
```

### `min-bit-length`

**Syntax:** `(min-bit-length value)`

Returns the fewest bits that hold VALUE, as `integer-length` does for its
integer. Leading zeros never count, and 0 gives 0.

```lisp
(min-bit-length 256)
;; => 9
(min-bit-length "0F")
;; => 4
```

### `twos-complement-p`

**Syntax:** `(twos-complement-p value &optional width)`

Returns true when VALUE fits a two's complement word of WIDTH bits, and false
when it doesn't. Such a word holds the integers from `(- (expt 2 (1- width)))` to
`(1- (expt 2 (1- width)))`. VALUE may be a negative integer here; bit-vectors,
octet-vectors and hexadecimal strings are read as non-negative.

WIDTH is a positive integer, and anything else signals a `type-error`. When it is
`nil` or left out, it is the width of VALUE itself: a bit-vector's length, eight
bits for each octet, four for each hexadecimal digit, and for an integer the whole
octets that its `integer-length` fills, at least one. An empty bit-vector,
octet-vector or string has no bits for a sign, so it gives false.

```lisp
(twos-complement-p 127 8)
;; => T
(twos-complement-p 128 8)
;; => NIL
(twos-complement-p -128 8)
;; => T
(twos-complement-p 255)
;; => NIL
(twos-complement-p #*011111111)
;; => T
(twos-complement-p "")
;; => NIL
(twos-complement-p 1 0)
;; signals type-error
```

---

Copyright &copy; 2014&ndash;2026, "the Phoeron" Colin J.E. Lupton and the Contributors. Released under the MIT License.

Back to the [BIT-SMASHER User Manual](index.md)
