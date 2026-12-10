;;; ACL2 model of the QPACK prefix integer.
;;;
;;; This mirrors the integer part of %QPACK-ENCODE-INT / %QPACK-DECODE-INT in
;;; cl-http3-codec/src/qpack.lisp:
;;;
;;;   * a value below the prefix maximum is one octet,
;;;   * a larger value emits the prefix maximum and then base-128
;;;     continuation octets, least significant group first.
;;;
;;; The first octet carries the field-line flags in its high bits.  The model
;;; keeps those flags in FIRST-BYTE and masks the low P bits with LOGHEAD,
;;; which is the same operation as the implementation's LOGAND with LOW-MASK.
;;;
;;; This is the prefix-integer layer only.  Huffman strings, field-line
;;; dispatch, the dynamic table, and the SBCL implementation are not modeled.

(in-package "ACL2")

(include-book "arithmetic-5/top" :dir :system)
(include-book "centaur/bitops/ihsext-basics" :dir :system)

(defun qpack-low-mask (prefix-bits)
  (1- (expt 2 prefix-bits)))

(defun qpack-enc-rest (n)
  (declare (xargs :measure (nfix n)))
  (if (or (not (natp n)) (< n 128))
      (list (nfix n))
    (cons (+ 128 (mod n 128))
          (qpack-enc-rest (floor n 128)))))

(defun qpack-dec-rest (bytes acc shift)
  (if (endp bytes)
      (mv nil nil)
    (let ((b (car bytes)))
      (if (not (and (natp b) (< b 256)))
          (mv nil nil)
        (if (< b 128)
            (mv (+ acc (* b (expt 2 shift))) (cdr bytes))
          (qpack-dec-rest (cdr bytes)
                          (+ acc (* (- b 128) (expt 2 shift)))
                          (+ shift 7)))))))

;; A recursive statement of what the decoder should return.  Making it a
;; function gives ACL2 an induction that carries the updated accumulator and
;; shift, which the direct dec-rest/enc-rest induction does not.
(defun qpack-dec-enc (n acc shift)
  (declare (xargs :measure (nfix n)))
  (if (or (not (natp n)) (< n 128))
      (mv (+ acc (* (nfix n) (expt 2 (nfix shift)))) nil)
    (qpack-dec-enc (floor n 128)
                   (+ acc (* (mod n 128) (expt 2 (nfix shift))))
                   (+ 7 (nfix shift)))))

(defthm qpack-dec-rest-enc-rest
  (implies (and (natp n) (natp acc) (natp shift))
           (equal (qpack-dec-rest (qpack-enc-rest n) acc shift)
                  (qpack-dec-enc n acc shift)))
  :hints (("Goal" :induct (qpack-dec-enc n acc shift))))

(defthm qpack-dec-enc-correct
  (implies (and (natp n) (natp acc) (natp shift))
           (equal (qpack-dec-enc n acc shift)
                  (mv (+ acc (* n (expt 2 shift))) nil))))

(defthm qpack-loghead-logior-low
  (implies (and (natp first) (natp value)
                (integerp p) (<= 0 p)
                (equal (loghead p first) 0)
                (< value (expt 2 p)))
           (equal (loghead p (logior first value)) value))
  :hints (("Goal" :in-theory (enable* ihsext-basic-thms))))

(defthm qpack-loghead-logior-max
  (implies (and (natp first) (integerp p) (<= 1 p)
                (equal (loghead p first) 0))
           (equal (loghead p (logior first (qpack-low-mask p)))
                  (qpack-low-mask p)))
  :hints (("Goal" :in-theory (enable* ihsext-basic-thms))))

(defun qpack-enc-int (value prefix-bits first-byte)
  (let ((max (qpack-low-mask prefix-bits)))
    (if (< value max)
        (list (logior first-byte value))
      (cons (logior first-byte max)
            (qpack-enc-rest (- value max))))))

(defun qpack-dec-int (bytes prefix-bits)
  (if (endp bytes)
      (mv nil nil)
    (let* ((max (qpack-low-mask prefix-bits))
           (value (loghead prefix-bits (car bytes))))
      (if (< value max)
          (mv value (cdr bytes))
        (qpack-dec-rest (cdr bytes) max 0)))))

(defthm qpack-dec-int-enc-int
  (implies (and (natp value)
                (integerp prefix-bits)
                (<= 1 prefix-bits)
                (natp first-byte)
                (equal (loghead prefix-bits first-byte) 0))
           (equal (qpack-dec-int (qpack-enc-int value prefix-bits first-byte)
                                  prefix-bits)
                  (mv value nil)))
  :hints (("Goal" :cases ((< value (qpack-low-mask prefix-bits)))
           :in-theory (enable qpack-enc-int qpack-dec-int))))

;; These are the bytes produced by cl-http3-codec's %QPACK-ENCODE-INT for the
;; same arguments; they keep the ACL2 model and the Lisp encoder aligned.
(defthm qpack-enc-int-examples
  (and (equal (qpack-enc-int 30 5 0) '(30))
       (equal (qpack-enc-int 31 5 0) '(31 0))
       (equal (qpack-enc-int 42 5 0) '(31 11))
       (equal (qpack-enc-int 17 6 #xc0) '(209))
       (equal (qpack-enc-int 63 6 #xc0) '(255 0))
       (equal (qpack-enc-int 1337 5 0) '(31 154 10))
       (equal (qpack-enc-int 1337 7 #x80) '(255 186 9))))

;; With trailing bytes: the decoder must leave them untouched.  This is what
;; the string layer needs after the length prefix.
(defun qpack-dec-enc-tail (n acc shift tail)
  (declare (xargs :measure (nfix n)))
  (if (or (not (natp n)) (< n 128))
      (mv (+ acc (* (nfix n) (expt 2 (nfix shift)))) tail)
    (qpack-dec-enc-tail (floor n 128)
                        (+ acc (* (mod n 128) (expt 2 (nfix shift))))
                        (+ 7 (nfix shift))
                        tail)))

(defthm qpack-dec-rest-enc-rest-append
  (implies (and (natp n) (natp acc) (natp shift))
           (equal (qpack-dec-rest (append (qpack-enc-rest n) tail)
                                  acc shift)
                  (qpack-dec-enc-tail n acc shift tail)))
  :hints (("Goal" :induct (qpack-dec-enc-tail n acc shift tail))))

(defthm qpack-dec-enc-tail-correct
  (implies (and (natp n) (natp acc) (natp shift))
           (equal (qpack-dec-enc-tail n acc shift tail)
                  (mv (+ acc (* n (expt 2 shift))) tail))))

(defthm qpack-dec-int-enc-int-append
  (implies (and (natp value)
                (integerp prefix-bits)
                (<= 1 prefix-bits)
                (natp first-byte)
                (equal (loghead prefix-bits first-byte) 0))
           (equal (qpack-dec-int
                   (append (qpack-enc-int value prefix-bits first-byte) tail)
                   prefix-bits)
                  (mv value tail)))
  :hints (("Goal" :cases ((< value (qpack-low-mask prefix-bits)))
           :in-theory (enable qpack-enc-int qpack-dec-int))))
