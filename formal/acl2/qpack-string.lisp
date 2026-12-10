;;; ACL2 model of QPACK identity strings.
;;;
;;; A QPACK string is an H bit, a length, and that many octets.  This book
;;; models the identity (H=0) form, which is what the codec emits unless the
;;; caller enables Huffman.  Huffman itself is a separate layer.

(in-package "ACL2")

(include-book "qpack-prefix")

(defun qpack-octet-listp (bytes)
  (if (endp bytes)
      t
    (and (natp (car bytes))
         (< (car bytes) 256)
         (qpack-octet-listp (cdr bytes)))))

(defun qpack-take (n bytes)
  (if (or (zp n) (endp bytes))
      nil
    (cons (car bytes) (qpack-take (1- n) (cdr bytes)))))

(defun qpack-drop (n bytes)
  (if (or (zp n) (endp bytes))
      bytes
    (qpack-drop (1- n) (cdr bytes))))

(defun qpack-enc-string (bytes)
  (append (qpack-enc-int (len bytes) 7 0) bytes))

(defun qpack-dec-string (bytes)
  (if (endp bytes)
      (mv nil nil nil)
    (mv-let (length rest)
        (qpack-dec-int bytes 7)
      (if (null length)
          (mv nil nil nil)
        (if (<= length (len rest))
            (mv t (qpack-take length rest) (qpack-drop length rest))
          (mv nil nil nil))))))

(defthm qpack-take-all
  (implies (true-listp bytes)
           (equal (qpack-take (len bytes) bytes) bytes)))

(defthm qpack-drop-all
  (implies (true-listp bytes)
           (equal (qpack-drop (len bytes) bytes) nil)))

(defthm qpack-dec-string-enc-string
  (implies (and (qpack-octet-listp bytes)
                (true-listp bytes))
           (equal (qpack-dec-string (qpack-enc-string bytes))
                  (mv t bytes nil)))
  :hints (("Goal" :in-theory (enable qpack-enc-string qpack-dec-string))))
