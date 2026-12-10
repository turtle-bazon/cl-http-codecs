;;; ACL2 model of a QPACK Huffman string (H=1).
;;;
;;; The framing is a prefixed length with the high H bit set, followed by the
;;; Huffman-coded payload.  The payload codec is qpack-huffman.lisp.

(in-package "ACL2")

(include-book "qpack-string")
(include-book "qpack-huffman")

(defun qpack-enc-huffman-string (bytes)
  (let ((payload (qpack-huff-encode-bytes bytes)))
    (append (qpack-enc-int (len payload) 7 #x80) payload)))

(defun qpack-dec-huffman-string (octets)
  (if (or (endp octets)
          (not (logbitp 7 (car octets))))
      (mv nil nil nil)
    (mv-let (length rest)
        (qpack-dec-int octets 7)
      (if (or (null length)
              (> length (len rest)))
          (mv nil nil nil)
        (let ((payload (qpack-take length rest)))
          (mv t (qpack-huff-decode-bytes payload)
              (qpack-drop length rest)))))))
