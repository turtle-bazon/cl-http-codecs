(in-package #:cl-http3-codec)

;;; ---- Frame type constants ----
(defconstant +frame-data+ 0)
(defconstant +frame-headers+ 1)
(defconstant +frame-cancel-push+ 3)
(defconstant +frame-settings+ 4)
(defconstant +frame-push-promise+ 5)
(defconstant +frame-goaway+ 7)
(defconstant +frame-max-push-id+ 13)

(defun frame-type-name (type)
  (case type
    (0 "DATA") (1 "HEADERS") (3 "CANCEL_PUSH") (4 "SETTINGS")
    (5 "PUSH_PROMISE") (7 "GOAWAY") (13 "MAX_PUSH_ID")
    (t (format nil "UNKNOWN(~D)" type))))

;;; ---- Frame structure ----
(defstruct (frame (:constructor %make-frame))
  (type 0 :type (integer 0 *))
  (payload nil))

(defun make-frame (type payload)
  (%make-frame :type type :payload (or payload (make-array 0 :element-type '(unsigned-byte 8)))))

;;; ---- Parsing ----
(defun parse-frame (octets &key (start 0) (end nil))
  "Parse one HTTP/3 frame. Returns (values frame consumed) or (values nil 0)."
  (let* ((end (or end (length octets)))
         (pos start))
    (multiple-value-bind (type type-len) (decode-varint octets :start pos :end end)
      (when (or (null type) (zerop type-len)) (return-from parse-frame (values nil 0)))
      (incf pos type-len)
      (multiple-value-bind (len len-len) (decode-varint octets :start pos :end end)
        (when (or (null len) (zerop len-len)) (return-from parse-frame (values nil 0)))
        (incf pos len-len)
        (when (> (+ pos len) end) (return-from parse-frame (values nil 0)))
        (let ((payload (if (zerop len)
                           (make-array 0 :element-type '(unsigned-byte 8))
                           (subseq octets pos (+ pos len)))))
          (values (make-frame type payload) (+ type-len len-len len)))))))

;;; ---- Serialization ----
(defun serialize-frame (frame)
  (let* ((type (frame-type frame))
         (payload (frame-payload frame))
         (len (length payload))
         (type-bytes (encode-varint type))
         (len-bytes (encode-varint len))
         (result (make-array (+ (length type-bytes) (length len-bytes) len)
                            :element-type '(unsigned-byte 8))))
    (replace result type-bytes)
    (replace result len-bytes :start1 (length type-bytes))
    (replace result payload :start1 (+ (length type-bytes) (length len-bytes)))
    result))

;;; ---- SETTINGS (HTTP/3 uses different IDs) ----
(defconstant +settings-qpack-max-table-capacity+ 1)
(defconstant +settings-max-field-section-size+ 6)
(defconstant +settings-qpack-blocked-streams+ 7)

(defun make-settings-frame (settings-alist)
  "SETTINGS-ALIST is list of (id . value) pairs."
  (let ((payload (make-array 0 :element-type '(unsigned-byte 8) :fill-pointer t :adjustable t)))
    (dolist (pair settings-alist)
      (let ((id-bytes (encode-varint (car pair)))
            (val-bytes (encode-varint (cdr pair))))
        (loop for b across id-bytes do (vector-push-extend b payload))
        (loop for b across val-bytes do (vector-push-extend b payload))))
    (make-frame +frame-settings+ (coerce payload '(simple-array (unsigned-byte 8) (*))))))

(defun parse-settings (payload)
  (let ((result nil) (pos 0) (end (length payload)))
    (loop while (< pos end) do
      (multiple-value-bind (id id-len) (decode-varint payload :start pos :end end)
        (when (or (null id) (zerop id-len)) (return))
        (incf pos id-len)
        (multiple-value-bind (val val-len) (decode-varint payload :start pos :end end)
          (when (or (null val) (zerop val-len)) (return))
          (incf pos val-len)
          (push (cons id val) result))))
    (nreverse result)))

;;; ---- GOAWAY ----
(defun make-goaway-frame (stream-id)
  (make-frame +frame-goaway+ (encode-varint stream-id)))

(defun parse-goaway (payload)
  (decode-varint payload))

;;; ---- MAX_PUSH_ID ----
(defun make-max-push-id-frame (push-id)
  (make-frame +frame-max-push-id+ (encode-varint push-id)))

(defun parse-max-push-id (payload)
  (decode-varint payload))

;;; ---- DATA frame helpers ----
(defun make-data-frame (payload)
  (make-frame +frame-data+ payload))

;;; ---- HEADERS frame helpers ----
(defun make-headers-frame (fragment)
  (make-frame +frame-headers+ fragment))

;;; ---- Parse multiple frames ----
(defun parse-frames (octets &key (start 0) (end nil))
  (let ((end (or end (length octets)))
        (pos start)
        (frames nil))
    (loop
      (multiple-value-bind (frame consumed)
          (parse-frame octets :start pos :end end)
        (when (or (null frame) (zerop consumed)) (return (nreverse frames)))
        (push frame frames)
        (incf pos consumed)
        (when (>= pos end) (return (nreverse frames)))))))