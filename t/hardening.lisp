;;;; t/hardening.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :bit-smasher-test)

;;; Each test here was falsified by 1.0.4 on SBCL 2.6.11 or ECL 21.2.1.

(deftest bad-hex-digits-rejected
    (:suite hardening :trials 200
     :claim "A hex string with a character that is not a hex digit signals TYPE-ERROR, wherever it stands")
  ;; 1.0.4 on ECL returned garbage ("zz" => 115) or crashed the image (BITS<- "g").
  (with-factors ((prefix (string-of :alphabet +hex-digits+ :max-length 6))
                 (bad (string-of :alphabet +not-hex-digits+ :min-length 1 :max-length 1))
                 (suffix (string-of :alphabet +hex-digits+ :max-length 6)))
    (let ((hex (concatenate 'string prefix bad suffix)))
      (expect-signals type-error (hex->bits hex))
      (expect-signals type-error (hex->octets hex))
      (expect-signals type-error (hex->int hex))
      (expect-signals type-error (hex<- hex))
      (expect-signals type-error (bits<- hex))
      (expect-signals type-error (octets<- hex))
      (expect-signals type-error (int<- hex)))))

(deftest hex-strings-returned-as-they-are (:suite hardening :trials 200
                                          :claim "HEX<- returns a hex string itself, simple or not, once it has checked its digits")
  ;; Until 2.0.0 HEX<- returned any string, "xyz" included, without looking at it.
  (with-factors ((hex (string-of :alphabet +hex-digits+ :max-length 12)))
    (let ((adjustable (adjustable-string hex)))
      (expect (eq hex (hex<- hex)))
      (expect (eq adjustable (hex<- adjustable)))))
  (expect-signals type-error (hex<- "xyz"))
  (expect-signals type-error (hex<- "0xFF"))
  (expect-signals type-error (hex<- (adjustable-string "f f"))))

(deftest odd-length-hex (:suite hardening
                         :claim "A hex string of odd length gives octets and integers as if it had a leading 0, and four bits per digit")
  ;; 1.0.4 signalled an index error for HEX->OCTETS, HEX->INT and INT<- of these.
  (expect-equal 15 (int<- "F"))
  (expect-equal #xabc (hex->int "abc"))
  (expect-equal (octets 10 188) (hex->octets "abc") :test #'equalp)
  (expect-equal (octets<- "0abc") (octets<- "abc") :test #'equalp)
  (expect-equal #*101010111100 (bits<- "abc") :description "unchanged: four bits per digit")
  (expect-equal 0 (int<- ""))
  (expect-equal (octets) (octets<- "") :test #'equalp))

(deftest non-simple-octets (:suite hardening :claim "Adjustable octet-vectors convert like simple ones")
  ;; 1.0.4 signalled TYPE-ERROR for INT<- of an adjustable octet-vector.
  (let ((octets (adjustable-octets 1 2)))
    (expect-equal #x0102 (int<- octets))
    (expect-equal #x0102 (octets->int octets))
    (expect-equal "0102" (hex<- octets))
    (expect-equal #*0000000100000010 (bits<- octets))
    (expect-equal 2 (byte-length octets))
    (expect-equal 9 (min-bit-length octets))))

(deftest non-simple-strings (:suite hardening :claim "Adjustable hex strings convert like simple ones")
  (expect-equal 255 (int<- (adjustable-string "0ff")))
  (expect-equal #*000011111111 (bits<- (adjustable-string "0ff")))
  (expect-equal (octets 0 255) (octets<- (adjustable-string "00ff")) :test #'equalp))

(deftest bit-map-not-shared (:suite hardening
                             :claim "Changing a bit-vector that HEX->BITS returned leaves later results alone")
  (let ((first (hex->bits "f")))
    (fill first 0)
    (expect-equal #*1111 (hex->bits "f"))
    (expect-equal #*1111 (bits<- "f"))))

(deftest non-simple-bit-vectors (:suite hardening :claim "Adjustable bit-vectors convert like simple ones")
  (let ((bv (make-array 4 :element-type 'bit :initial-contents '(1 0 1 1) :adjustable t)))
    (expect-equal 11 (int<- bv))
    (expect-equal (octets 11) (octets<- bv) :test #'equalp)))

(deftest bad-octal-digits-rejected
    (:suite hardening :trials 200
     :claim "An octal string with a character that is not 0 to 7 signals TYPE-ERROR, wherever it stands")
  (with-factors ((prefix (string-of :alphabet +octal-digits+ :max-length 6))
                 (bad (string-of :alphabet +not-octal-digits+ :min-length 1 :max-length 1))
                 (suffix (string-of :alphabet +octal-digits+ :max-length 6)))
    (let ((octal (concatenate 'string prefix bad suffix)))
      (expect-signals type-error (octal->int octal))
      (expect-signals type-error (octal->bits octal))
      (expect-signals type-error (octal->octets octal))
      (expect-signals type-error (octal->hex octal)))))

(deftest octal-refuses-what-parse-integer-takes
    (:suite hardening :claim "Spaces, signs and #o are not octal digits, and OCTAL<- refuses what the other general functions do")
  (dolist (octal '(" 17" "17 " "+17" "-17" "#o17"))
    (expect-signals type-error (octal->int octal)))
  (dolist (data (list 1.5 1/2 nil #(0) "xyz"))
    (expect-signals type-error (octal<- data))))

(deftest non-simple-octal (:suite hardening :claim "Adjustable octal strings, and other adjustable data, convert like simple ones")
  (expect-equal 255 (octal->int (adjustable-string "0377")))
  (expect-equal #*000011111111 (octal->bits (adjustable-string "0377")))
  (expect-equal "402" (octal<- (adjustable-octets 1 2)))
  (expect-equal "377" (hex->octal (adjustable-string "0ff"))))
