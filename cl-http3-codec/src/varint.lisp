(in-package #:cl-http3-codec)

;;; QUIC variable-length integer (RFC 9000 16)
;;; 1 byte: 0-63 (6 bits)
;;; 2 bytes: 64-16383 (14 bits)
;;; 4 bytes: 16384-1073741823 (30 bits)
;;; 8 bytes: 1073741824-... (62 bits)

(defun encode-varint (value &optional (stream nil))
  "Encode VALUE as a QUIC varint. Returns octet vector or writes to STREAM."
  (let ((result (make-array 0 :element-type '(unsigned-byte 8) :fill-pointer t :adjustable t)))
    (cond
      ((< value 64)
       (vector-push-extend value result))
      ((< value 16384)
       (vector-push-extend (logior #x40 (ldb (byte 6 8) value)) result)
       (vector-push-extend (ldb (byte 8 0) value) result))
      ((< value 1073741824)
       (vector-push-extend (logior #x80 (ldb (byte 6 24) value)) result)
       (vector-push-extend (ldb (byte 8 16) value) result)
       (vector-push-extend (ldb (byte 8 8) value) result)
       (vector-push-extend (ldb (byte 8 0) value) result))
      (t
       (vector-push-extend (logior #xC0 (ldb (byte 6 56) value)) result)
       (dotimes (i 7)
         (vector-push-extend (ldb (byte 8 (* 8 (- 6 i))) value) result))))
    (if stream
        (progn (loop for b across result do (write-byte b stream)) result)
        (coerce result '(simple-array (unsigned-byte 8) (*))))))

(defun decode-varint (octets &key (start 0) (end nil))
  "Decode a varint. Returns (values value consumed) or (values nil 0)."
  (let* ((end (or end (length octets)))
         (first (when (< start end) (aref octets start))))
    (when (null first) (return-from decode-varint (values nil 0)))
    (let ((prefix (logand first #xC0)))
      (cond
        ((= prefix 0)
         (values (logand first #x3F) 1))
        ((= prefix #x40)
         (when (< end (+ start 2)) (return-from decode-varint (values nil 0)))
         (values (+ (* (logand first #x3F) 256) (aref octets (1+ start))) 2))
        ((= prefix #x80)
         (when (< end (+ start 4)) (return-from decode-varint (values nil 0)))
         (values (+ (* (logand first #x3F) 16777216)
                    (* (aref octets (+ start 1)) 65536)
                    (* (aref octets (+ start 2)) 256)
                    (aref octets (+ start 3))) 4))
        (t
         (when (< end (+ start 8)) (return-from decode-varint (values nil 0)))
         (let ((value 0))
           (dotimes (i 8)
             (setf value (+ (* value 256) (aref octets (+ start i)))))
           (values (logand value #x3FFFFFFFFFFFFFFF) 8)))))))