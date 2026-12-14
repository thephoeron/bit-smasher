;;;; t/measurement.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :bit-smasher-test)

;;; Known answers, carried over from the Prove suite of 1.0.4.

(deftest twos-complement-known-answers (:suite measurement :claim "TWOS-COMPLEMENT-P gives the 1.0.4 answers")
  (expect (twos-complement-p 0))
  (expect (not (twos-complement-p 1)))
  (expect (twos-complement-p 2))
  (expect (not (twos-complement-p 256)) "README")
  (expect (twos-complement-p 255) "README"))

(deftest byte-length-known-answers (:suite measurement :claim "BYTE-LENGTH gives the 1.0.4 answers")
  (expect-equal 1 (byte-length 255))
  (expect-equal 1 (byte-length "FF"))
  (expect-equal 1 (byte-length #*11111111))
  (expect-equal 1 (byte-length (octets<- 255)))
  (expect-signals type-error (byte-length #(255)))
  (expect-equal 2 (byte-length "A0FF") :description "README")
  (expect-equal 3 (byte-length 65536) :description "README"))

(deftest wide-bit-length-known-answers (:suite measurement :claim "WIDE-BIT-LENGTH gives the 1.0.4 answers")
  (expect-equal 8 (wide-bit-length 255))
  (expect-equal 8 (wide-bit-length "FF"))
  (expect-equal 8 (wide-bit-length #*11111111))
  (expect-equal 8 (wide-bit-length (octets<- 255)))
  (expect-signals type-error (wide-bit-length #(255)))
  (expect-equal 16 (wide-bit-length 256) :description "README"))

(deftest min-bit-length-known-answers (:suite measurement :claim "MIN-BIT-LENGTH gives the 1.0.4 answers")
  (expect-equal 8 (min-bit-length 255))
  (expect-equal 8 (min-bit-length "FF"))
  (expect-equal 8 (min-bit-length #*11111111))
  (expect-equal 8 (min-bit-length (octets<- 255)))
  (expect-signals type-error (min-bit-length #(255)))
  (expect-equal 9 (min-bit-length 256) :description "README"))

(deftest lengths-match-cl (:suite measurement :trials 300
                           :claim "The lengths agree with INTEGER-LENGTH for every kind of input")
  (with-factors ((n (sized-naturals)))
    (let ((octet-count (max 1 (ceiling (integer-length n) 8))))
      (dolist (form (list n (bits<- n) (octets<- n) (hex<- n)))
        (expect-equal (integer-length n) (min-bit-length form))
        (expect-equal (* 8 octet-count) (wide-bit-length form))
        ;; As in 1.0.4, a bit-vector of zeros converts to no octets, so its
        ;; BYTE-LENGTH is 0 where the integer 0's is 1.
        (expect-equal (if (and (zerop n) (bit-vector-p form)) 0 octet-count)
                      (byte-length form))
        (expect-equal (evenp (integer-length n)) (twos-complement-p form))))))

(deftest zero-bit-vectors (:suite measurement :claim "A bit-vector of zeros has the 1.0.4 octets and byte length")
  (expect-equal (octets) (octets<- #*00000000) :test #'equalp)
  (expect-equal 0 (byte-length #*00000000))
  (expect-equal 1 (byte-length 0)))
