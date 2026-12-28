;;;; t/conversion.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :bit-smasher-test)

;;; Known answers, carried over from the Prove suite of 1.0.4.

(defparameter +ten-to-64-hex+ "184f03e93ff9f4daa797ed6e38ed64bf6a1f010000000000000000"
  "10 to the power 64 as a lowercase hexadecimal string.")
(defparameter +ten-to-64-octets+
  '(24 79 3 233 63 249 244 218 167 151 237 110 56 237 100 191 106 31 1 0 0 0 0 0 0 0 0)
  "10 to the power 64 as a list of octets, most significant first.")
(defparameter +ten-to-64-bits+
  #*000110000100111100000011111010010011111111111001111101001101101010100111100101111110110101101110001110001110110101100100101111110110101000011111000000010000000000000000000000000000000000000000000000000000000000000000
  "10 to the power 64 as a bit-vector of whole octets.")

(deftest hex-known-answers (:suite conversion :claim "HEX<- gives the 1.0.4 answers")
  (expect-equal "00" (hex<- 0))
  (expect-equal +ten-to-64-hex+ (hex<- (expt 10 64)))
  (expect-equal "FF" (hex<- (octets<- 255)) :test #'equalp)
  (expect-equal "FF" (hex<- "FF"))
  (expect-signals type-error (hex<- #(0))))

(deftest bits-known-answers (:suite conversion :claim "BITS<- gives the 1.0.4 answers")
  (expect-equal #*00000000 (bits<- 0))
  (expect-equal +ten-to-64-bits+ (bits<- (expt 10 64)))
  (expect-equal #*11111111 (bits<- "FF"))
  (expect-equal #*11111111 (bits<- (octets<- "FF")))
  (expect-equal #*1000 (bits<- #*1000))
  (expect-signals type-error (bits<- #(0))))

(deftest octets-known-answers (:suite conversion :claim "OCTETS<- gives the 1.0.4 answers")
  (expect-equal (apply #'octets +ten-to-64-octets+) (octets<- (expt 10 64)) :test #'equalp)
  (expect-equal #(0) (octets<- 0) :test #'equalp)
  (expect-equal #(255) (octets<- #*11111111) :test #'equalp)
  (expect-equal #(255) (octets<- "FF") :test #'equalp)
  (expect-equal #(255) (octets<- (octets<- 255)) :test #'equalp)
  (expect-signals type-error (octets<- #(0))))

(deftest int-known-answers (:suite conversion :claim "INT<- gives the 1.0.4 answers")
  (expect-equal (expt 10 64) (int<- (bits<- (expt 10 64))))
  (expect-equal 0 (int<- 0))
  (expect-equal 255 (int<- "FF"))
  (expect-equal 255 (int<- (octets<- 255)))
  (expect-equal 255 (int<- 255))
  (expect-signals type-error (int<- #(0))))

(deftest cross-known-answers (:suite conversion :claim "Bit-vectors convert to the same hex and octets as their integer")
  (expect (string-equal (hex<- (bits<- (expt 10 64))) (hex<- (expt 10 64))))
  (expect (equalp (octets<- (bits<- (expt 10 64))) (octets<- (expt 10 64)))))

(deftest readme-examples (:suite conversion :claim "The README's conversion examples hold")
  (expect-equal #*11110000 (bits<- "F0"))
  (expect-equal #*11110000 (bits<- 240))
  (expect-equal 240 (int<- #*11110000))
  (expect-equal #*11110000 (hex->bits "F0"))
  (expect-equal #*00001010 (int->bits 10))
  (expect-equal #*11110100 (octets->bits (int->octets 244)))
  (expect-equal #*11111111 (bits<- 255))
  (expect-equal #*0000000100000000 (bits<- 256)))

;;; Round trips and independent references, over drawn input.

(deftest integer-round-trips (:suite conversion :trials 300
                              :claim "A non-negative integer survives a trip through bits, octets and hex")
  (with-factors ((n (sized-naturals)))
    (expect-equal n (int<- (bits<- n)))
    (expect-equal n (int<- (octets<- n)))
    (expect-equal n (int<- (hex<- n)))
    (expect-equal n (bits->int (int->bits n)))
    (expect-equal n (octets->int (int->octets n)))
    (expect-equal n (hex->int (int->hex n)))))

(deftest int->hex-matches-format (:suite conversion :trials 300
                                  :claim "INT->HEX is FORMAT's lowercase hex, padded to whole octets")
  (with-factors ((n (sized-naturals)))
    (let ((plain (if (zerop n) "" (string-downcase (format nil "~X" n)))))
      (expect-equal (if (oddp (length plain)) (concatenate 'string "0" plain) plain)
                    (int->hex n)))))

(deftest bits->int-matches-parse-integer (:suite conversion :trials 300
                                          :claim "BITS->INT reads bits most significant first, as PARSE-INTEGER in radix 2 does")
  (with-factors ((bits (list-of (integers 0 1) :max-length 300)))
    (let ((bv (bits-from-list bits)))
      (expect-equal (reference-bits->int bv) (bits->int bv))
      (expect-equal (length bv) (nth-value 1 (bits->int bv))))))

(deftest hex->int-matches-parse-integer (:suite conversion :trials 300
                                         :claim "HEX->INT and INT<- read any hex string, odd lengths included, as PARSE-INTEGER in radix 16 does")
  (with-factors ((hex (string-of :alphabet +hex-digits+ :min-length 1 :max-length 70)))
    (expect-equal (parse-integer hex :radix 16) (hex->int hex))
    (expect-equal (parse-integer hex :radix 16) (int<- hex))))

(deftest hex->bits-width (:suite conversion :trials 200
                          :claim "HEX->BITS gives four bits per digit, with the hex string's value")
  (with-factors ((hex (string-of :alphabet +hex-digits+ :max-length 70)))
    (let ((bv (hex->bits hex)))
      (expect-equal (* 4 (length hex)) (length bv))
      (expect-equal (if (string= hex "") 0 (parse-integer hex :radix 16)) (bits->int bv)))))

(deftest octets-width (:suite conversion :trials 200
                       :claim "INT->OCTETS uses as few octets as hold the integer, and BITS<- pads to whole octets")
  (with-factors ((n (sized-naturals)))
    (expect-equal (ceiling (integer-length n) 8) (length (int->octets n)))
    (expect-equal (* 8 (max 1 (ceiling (integer-length n) 8))) (length (bits<- n)))))

;;; Octal strings.

(deftest octal-known-answers (:suite conversion :claim "The octal conversions give the right answers for numbers worked out by hand")
  (expect-equal "377" (octal<- 255))
  (expect-equal "377" (octal<- #*11111111))
  (expect-equal "377" (octal<- (octets 255)))
  (expect-equal "27" (octal<- "17") :description "a string is hexadecimal: #x17 is 23")
  (expect-equal "17" (int->octal 15))
  (expect-equal "17" (bits->octal #*00001111))
  (expect-equal "400" (octets->octal (octets 0 1 0)))
  (expect-equal "377" (hex->octal "fF"))
  (expect-equal 15 (octal->int "17"))
  (expect-equal #*001111 (octal->bits "17"))
  (expect-equal (octets 255) (octal->octets "377") :test #'equalp)
  (expect-equal "ff" (octal->hex "377"))
  (expect-equal 23 (int<- "17") :description "the general functions still read hexadecimal"))

(deftest octal-zero-and-empty (:suite conversion :claim "Zero is \"0\" in octal, and an empty octal string is 0")
  (dolist (zero (list 0 #*0000 #* (octets 0) (octets) "00" ""))
    (expect-equal "0" (octal<- zero)))
  (dolist (zero '("" "0" "000"))
    (expect-equal 0 (octal->int zero))
    (expect-equal "00" (octal->hex zero))
    (expect-equal (octets) (octal->octets zero) :test #'equalp)
    (expect-equal (* 3 (length zero)) (length (octal->bits zero)))
    (expect (not (find 1 (octal->bits zero))))))

(deftest octal-round-trips (:suite conversion :trials 300
                            :claim "A non-negative integer survives a trip through octal, from every kind of data")
  (with-factors ((n (sized-naturals)))
    (let ((octal (int->octal n)))
      (expect-equal n (octal->int octal))
      (expect-equal n (bits->int (octal->bits octal)))
      (expect-equal n (octets->int (octal->octets octal)))
      (expect-equal n (hex->int (octal->hex octal)))
      (expect-equal octal (bits->octal (bits<- n)))
      (expect-equal octal (octets->octal (octets<- n)))
      (expect-equal octal (hex->octal (hex<- n)))
      (dolist (form (list n (bits<- n) (octets<- n) (hex<- n)))
        (expect-equal octal (octal<- form))))))

(deftest int->octal-matches-format (:suite conversion :trials 300
                                    :claim "INT->OCTAL gives what FORMAT's ~O does, whatever the printer's base and radix")
  (with-factors ((n (sized-naturals)))
    (expect-equal (format nil "~O" n)
                  (let ((*print-base* 16) (*print-radix* t)) (int->octal n)))))

(deftest octal->int-matches-cl (:suite conversion :trials 300
                                :claim "OCTAL->INT reads octal digits, leading zeros included, as PARSE-INTEGER and #o do")
  (with-factors ((octal (string-of :alphabet +octal-digits+ :min-length 1 :max-length 90)))
    (expect-equal (parse-integer octal :radix 8) (octal->int octal))
    (expect-equal (read-from-string (concatenate 'string "#o" octal)) (octal->int octal))))

(deftest octal->bits-width (:suite conversion :trials 200
                            :claim "OCTAL->BITS gives three bits per digit, with the octal string's value")
  (with-factors ((octal (string-of :alphabet +octal-digits+ :max-length 90)))
    (let ((bits (octal->bits octal)))
      (expect-equal (* 3 (length octal)) (length bits))
      (expect-equal (octal->int octal) (bits->int bits)))))

(deftest octal-goes-by-value (:suite conversion :trials 200
                              :claim "OCTAL->OCTETS and OCTAL->HEX ignore leading zeros, as INT->OCTETS and HEX<- do for the integer")
  (with-factors ((octal (string-of :alphabet +octal-digits+ :max-length 90)))
    (let ((n (octal->int octal)))
      (expect-equal (int->octets n) (octal->octets octal) :test #'equalp)
      (expect-equal (hex<- n) (octal->hex octal)))))
