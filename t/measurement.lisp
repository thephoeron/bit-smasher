;;;; t/measurement.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :bit-smasher-test)

;;; Known answers, carried over from the Prove suite of 1.0.4.

(deftest twos-complement-known-answers
    (:suite measurement :claim "TWOS-COMPLEMENT-P is true from -128 to 127 in 8 bits, and uses the value's own width when none is given")
  ;; Until 2.0.0 it was true when MIN-BIT-LENGTH was even, so 255 and 256 gave
  ;; the opposite answers and there was no WIDTH.
  (expect (twos-complement-p 127 8))
  (expect (not (twos-complement-p 128 8)))
  (expect (twos-complement-p -128 8))
  (expect (not (twos-complement-p -129 8)))
  (expect (twos-complement-p 0))
  (expect (twos-complement-p 1))
  (expect (not (twos-complement-p 255)) "README")
  (expect (twos-complement-p 256) "README: two octets")
  (expect (twos-complement-p 255 16) "README")
  (expect (twos-complement-p -128))
  (expect (not (twos-complement-p -129)))
  (expect (not (twos-complement-p "FF")))
  (expect (twos-complement-p "0FF") "12 bits")
  (expect (not (twos-complement-p #*1)))
  (expect (twos-complement-p #*01))
  (expect (not (twos-complement-p (octets 128))))
  (expect (twos-complement-p (octets 0 128))))

(deftest twos-complement-matches-signed-byte
    (:suite measurement :trials 500
     :claim "TWOS-COMPLEMENT-P agrees with the type (SIGNED-BYTE WIDTH), negative integers included")
  (with-factors ((n (sized-naturals)) (offset (integers -2 2)))
    (let ((near (max 1 (+ (integer-length n) offset))))
      (dolist (width (list 1 8 near 300))
        (let ((expected (and (typep n `(signed-byte ,width)) t)))
          (dolist (form (list n (bits<- n) (octets<- n) (hex<- n)))
            (expect-equal expected (twos-complement-p form width))))
        (expect-equal (and (typep (- n) `(signed-byte ,width)) t)
                      (twos-complement-p (- n) width))))))

(deftest twos-complement-own-width
    (:suite measurement :trials 300
     :claim "Without a width, TWOS-COMPLEMENT-P is true when the leading bit of the data is 0")
  (with-factors ((bits (list-of (integers 0 1) :min-length 1 :max-length 70))
                 (hex (string-of :alphabet +hex-digits+ :min-length 1 :max-length 20))
                 (bytes (list-of (integers 0 255) :min-length 1 :max-length 10)))
    (expect-equal (zerop (first bits)) (twos-complement-p (bits-from-list bits)))
    (expect-equal (< (digit-char-p (char hex 0) 16) 8) (twos-complement-p hex))
    (expect-equal (< (first bytes) 128) (twos-complement-p (apply #'octets bytes)))
    (let ((n (octets->int (apply #'octets bytes))))
      (expect-equal (zerop (bit (bits<- n) 0)) (twos-complement-p n)))))

(deftest twos-complement-edges
    (:suite measurement :claim "Empty data has no width of its own, and a width must be a positive integer")
  (dolist (empty (list #* (octets) ""))
    (expect (not (twos-complement-p empty)))
    (expect (twos-complement-p empty 1)))
  (dolist (width '(0 -8 8.0 "8"))
    (expect-signals type-error (twos-complement-p 1 width)))
  (expect-signals type-error (twos-complement-p 1.5))
  (expect-signals type-error (twos-complement-p 1.5 8))
  (expect-signals type-error (twos-complement-p "xyz"))
  (expect-signals type-error (twos-complement-p "xyz" 8)))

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
                      (byte-length form))))))

(deftest zero-bit-vectors (:suite measurement :claim "A bit-vector of zeros has the 1.0.4 octets and byte length")
  (expect-equal (octets) (octets<- #*00000000) :test #'equalp)
  (expect-equal 0 (byte-length #*00000000))
  (expect-equal 1 (byte-length 0)))
