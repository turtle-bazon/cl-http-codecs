;;; ACL2 model of the QPACK/HPACK Huffman string payload.
;;;
;;; This is the executable wire-format model: the RFC 7541 Appendix B table,
;;; bit packing with one padding, and a bit-at-a-time prefix decoder.  It is
;;; intended for differential vectors first; the general prefix-free/round-trip
;;; proof is a separate, larger exercise.

(in-package "ACL2")

(include-book "qpack-huffman-table")

(defun qpack-huff-entry (index)
  (nth index *qpack-huffman-table*))

(defun qpack-huff-code (index)
  (car (qpack-huff-entry index)))

(defun qpack-huff-nbits (index)
  (cdr (qpack-huff-entry index)))

(defun qpack-huff-code-bits (code nbits)
  (if (zp nbits)
      nil
    (cons (if (logbitp (1- nbits) code) 1 0)
          (qpack-huff-code-bits code (1- nbits)))))

(defun qpack-huff-bits-at (bits index)
  (if (endp bits)
      1
    (if (zp index)
        (car bits)
      (qpack-huff-bits-at (cdr bits) (1- index)))))

(defun qpack-huff-byte-from-bits (bits)
  (+ (* 128 (qpack-huff-bits-at bits 0))
     (* 64 (qpack-huff-bits-at bits 1))
     (* 32 (qpack-huff-bits-at bits 2))
     (* 16 (qpack-huff-bits-at bits 3))
     (* 8 (qpack-huff-bits-at bits 4))
     (* 4 (qpack-huff-bits-at bits 5))
     (* 2 (qpack-huff-bits-at bits 6))
     (qpack-huff-bits-at bits 7)))

(defun qpack-huff-drop (n bits)
  (if (or (zp n) (endp bits))
      bits
    (qpack-huff-drop (1- n) (cdr bits))))

(defthm qpack-huff-drop-shortens
  (implies (and (consp bits) (posp n))
           (< (len (qpack-huff-drop n bits)) (len bits))))

(defun qpack-huff-bits-to-octets (bits)
  (declare (xargs :measure (len bits)))
  (if (endp bits)
      nil
    (cons (qpack-huff-byte-from-bits bits)
          (qpack-huff-bits-to-octets (qpack-huff-drop 8 bits)))))

(defun qpack-huff-encode-bits (bytes)
  (if (endp bytes)
      nil
    (append (qpack-huff-code-bits
             (qpack-huff-code (car bytes))
             (qpack-huff-nbits (car bytes)))
            (qpack-huff-encode-bits (cdr bytes)))))

(defun qpack-huff-encode-bytes (bytes)
  (qpack-huff-bits-to-octets (qpack-huff-encode-bits bytes)))

(defun qpack-huff-octets-to-bits (octets)
  (if (endp octets)
      nil
    (append (qpack-huff-code-bits (car octets) 8)
            (qpack-huff-octets-to-bits (cdr octets)))))

(defun qpack-huff-prefixp (a b)
  (if (endp a)
      t
    (and (consp b)
         (equal (car a) (car b))
         (qpack-huff-prefixp (cdr a) (cdr b)))))

(defun qpack-huff-find (bits table index)
  (declare (xargs :measure (len table)))
  (if (endp table)
      (mv nil nil)
    (let* ((entry (car table))
           (code-bits (qpack-huff-code-bits (car entry) (cdr entry))))
      (if (qpack-huff-prefixp code-bits bits)
          (mv index (qpack-huff-drop (len code-bits) bits))
        (qpack-huff-find bits (cdr table) (1+ index))))))

(defun qpack-huff-decode-bits (bits table fuel)
  (declare (xargs :measure (nfix fuel)))
  (if (or (zp fuel) (endp bits))
      nil
    (mv-let (symbol rest)
        (qpack-huff-find bits table 0)
      (if (null symbol)
          nil
        (cons symbol (qpack-huff-decode-bits rest table (1- fuel)))))))

(defun qpack-huff-decode-bytes (octets)
  (let ((bits (qpack-huff-octets-to-bits octets)))
    (qpack-huff-decode-bits bits *qpack-huffman-table* (len bits))))
