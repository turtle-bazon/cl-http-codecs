(in-package #:cl-http2-codec)

;;; ---- Frame type constants ----

(defconstant +frame-data+ 0)
(defconstant +frame-headers+ 1)
(defconstant +frame-priority+ 2)
(defconstant +frame-rst-stream+ 3)
(defconstant +frame-settings+ 4)
(defconstant +frame-push-promise+ 5)
(defconstant +frame-ping+ 6)
(defconstant +frame-goaway+ 7)
(defconstant +frame-window-update+ 8)
(defconstant +frame-continuation+ 9)

(defconstant +frame-header-size+ 9)

(defun frame-type-name (type)
  (case type
    (0 "DATA") (1 "HEADERS") (2 "PRIORITY") (3 "RST_STREAM")
    (4 "SETTINGS") (5 "PUSH_PROMISE") (6 "PING") (7 "GOAWAY")
    (8 "WINDOW_UPDATE") (9 "CONTINUATION") (t (format nil "UNKNOWN(~D)" type))))

;;; ---- Frame header ----

(defstruct (frame-header (:constructor %make-frame-header))
  (length 0 :type (integer 0 #xFFFFFF))
  (type 0 :type (integer 0 255))
  (flags 0 :type (integer 0 255))
  (stream-id 0 :type (integer 0 #x7FFFFFFF)))

(defstruct (frame (:constructor %make-frame))
  (header nil :type (or null frame-header))
  (payload nil))  ; (simple-array (unsigned-byte 8) (*)) or nil

(defun make-frame-header (&key (length 0) (type 0) (flags 0) (stream-id 0))
  (%make-frame-header :length length :type type :flags flags :stream-id stream-id))

(defun make-frame (&key header payload)
  (%make-frame :header (or header (make-frame-header)) :payload payload))

;;; ---- Parsing ----

(defun parse-frame (octets &key (start 0) (end nil))
  "Parse one HTTP/2 frame from OCTETS. Returns (values frame consumed) or
(values nil 0) if not enough bytes. END defaults to (length OCTETS)."
  (let* ((octets (if (typep octets '(simple-array (unsigned-byte 8) (*))) octets
                    (coerce octets '(simple-array (unsigned-byte 8) (*)))))
         (end (or end (length octets))))
    (when (< (- end start) +frame-header-size+)
      (return-from parse-frame (values nil 0)))
    (let* ((b0 (aref octets start))
           (b1 (aref octets (+ start 1)))
           (b2 (aref octets (+ start 2)))
           (length (+ (* b0 65536) (* b1 256) b2))
           (type (aref octets (+ start 3)))
           (flags (aref octets (+ start 4)))
           (stream-id (+ (* (aref octets (+ start 5)) 16777216)
                         (* (aref octets (+ start 6)) 65536)
                         (* (aref octets (+ start 7)) 256)
                         (aref octets (+ start 8))))
           ;; R bit (reserved) is bit 31; mask it off
           (stream-id (logand stream-id #x7FFFFFFF)))
      (when (< (- end start) (+ +frame-header-size+ length))
        (return-from parse-frame (values nil 0)))
      (let ((payload (if (zerop length)
                         (make-array 0 :element-type '(unsigned-byte 8))
                         (subseq octets (+ start +frame-header-size+)
                                 (+ start +frame-header-size+ length))))
            (header (make-frame-header :length length :type type :flags flags :stream-id stream-id)))
        (values (make-frame :header header :payload payload)
                (+ +frame-header-size+ length))))))

;;; ---- Serialization ----

(defun serialize-frame (frame)
  "Serialize an HTTP/2 frame to an octet vector."
  (let* ((header (frame-header frame))
         (length (frame-header-length header))
         (type (frame-header-type header))
         (flags (frame-header-flags header))
         (stream-id (frame-header-stream-id header))
         (payload (or (frame-payload frame)
                      (make-array 0 :element-type '(unsigned-byte 8))))
         (result (make-array (+ +frame-header-size+ length)
                            :element-type '(unsigned-byte 8))))
    ;; Length (3 bytes, big-endian)
    (setf (aref result 0) (ldb (byte 8 16) length)
          (aref result 1) (ldb (byte 8 8) length)
          (aref result 2) (ldb (byte 8 0) length))
    ;; Type
    (setf (aref result 3) type)
    ;; Flags
    (setf (aref result 4) flags)
    ;; Stream ID (4 bytes, R bit = 0)
    (setf (aref result 5) (ldb (byte 8 24) stream-id)
          (aref result 6) (ldb (byte 8 16) stream-id)
          (aref result 7) (ldb (byte 8 8) stream-id)
          (aref result 8) (ldb (byte 8 0) stream-id))
    ;; Payload
    (when (plusp length)
      (replace result payload :start1 +frame-header-size+))
    result))

;;; ---- Frame flags ----

(defconstant +flag-end-stream+ #x01)
(defconstant +flag-end-headers+ #x04)
(defconstant +flag-padded+ #x08)
(defconstant +flag-priority+ #x20)
(defconstant +flag-ack+ #x01)  ; for SETTINGS and PING

(defun frame-flag-p (frame flag)
  (logtest flag (frame-header-flags (frame-header frame))))

(defun set-frame-flag (frame flag &optional (value t))
  (let ((header (frame-header frame)))
    (setf (frame-header-flags header)
          (if value
              (logior (frame-header-flags header) flag)
              (logand (frame-header-flags header) (lognot flag))))))

;;; ---- Settings frame helpers ----

(defconstant +settings-header-table-size+ 1)
(defconstant +settings-enable-push+ 2)
(defconstant +settings-max-concurrent-streams+ 3)
(defconstant +settings-initial-window-size+ 4)
(defconstant +settings-max-frame-size+ 5)
(defconstant +settings-max-header-list-size+ 6)

(defun make-settings-frame (settings-alist &key (stream-id 0) (ack nil))
  "SETTINGS-ALIST is a list of (id . value) pairs."
  (let* ((payload-size (* 6 (length settings-alist)))
         (payload (make-array payload-size :element-type '(unsigned-byte 8)))
         (pos 0))
    (dolist (pair settings-alist)
      (let ((id (car pair)) (value (cdr pair)))
        (setf (aref payload pos) (ldb (byte 8 8) id)
              (aref payload (1+ pos)) (ldb (byte 8 0) id)
              (aref payload (+ pos 2)) (ldb (byte 8 24) value)
              (aref payload (+ pos 3)) (ldb (byte 8 16) value)
              (aref payload (+ pos 4)) (ldb (byte 8 8) value)
              (aref payload (+ pos 5)) (ldb (byte 8 0) value))
        (incf pos 6)))
    (make-frame :header (make-frame-header
                        :length payload-size
                        :type +frame-settings+
                        :flags (if ack +flag-ack+ 0)
                        :stream-id stream-id)
                :payload payload)))

(defun parse-settings (payload)
  "Parse a SETTINGS frame payload into an alist of (id . value)."
  (let ((result nil)
        (len (length payload))
        (pos 0))
    (loop while (< pos len) do
      (let ((id (+ (* (aref payload pos) 256) (aref payload (1+ pos))))
            (value (+ (* (aref payload (+ pos 2)) 16777216)
                      (* (aref payload (+ pos 3)) 65536)
                      (* (aref payload (+ pos 4)) 256)
                      (aref payload (+ pos 5)))))
        (push (cons id value) result)
        (incf pos 6)))
    (nreverse result)))

;;; ---- Window update ----

(defun make-window-update-frame (stream-id increment)
  (let ((payload (make-array 4 :element-type '(unsigned-byte 8))))
    (setf (aref payload 0) (ldb (byte 8 24) increment)
          (aref payload 1) (ldb (byte 8 16) increment)
          (aref payload 2) (ldb (byte 8 8) increment)
          (aref payload 3) (ldb (byte 8 0) increment))
    (make-frame :header (make-frame-header
                        :length 4
                        :type +frame-window-update+
                        :flags 0
                        :stream-id stream-id)
                :payload payload)))

(defun parse-window-update (payload)
  (let ((increment (+ (* (aref payload 0) 16777216)
                      (* (aref payload 1) 65536)
                      (* (aref payload 2) 256)
                      (aref payload 3))))
    (logand increment #x7FFFFFFF)))

;;; ---- Ping ----

(defun make-ping-frame (data &key (ack nil))
  (let ((payload (make-array 8 :element-type '(unsigned-byte 8))))
    (dotimes (i 8)
      (setf (aref payload i) (if (< i (length data)) (aref data i) 0)))
    (make-frame :header (make-frame-header
                        :length 8
                        :type +frame-ping+
                        :flags (if ack +flag-ack+ 0)
                        :stream-id 0)
                :payload payload)))

;;; ---- RST_STREAM ----

(defun make-rst-stream-frame (stream-id error-code)
  (let ((payload (make-array 4 :element-type '(unsigned-byte 8))))
    (setf (aref payload 0) (ldb (byte 8 24) error-code)
          (aref payload 1) (ldb (byte 8 16) error-code)
          (aref payload 2) (ldb (byte 8 8) error-code)
          (aref payload 3) (ldb (byte 8 0) error-code))
    (make-frame :header (make-frame-header
                        :length 4
                        :type +frame-rst-stream+
                        :flags 0
                        :stream-id stream-id)
                :payload payload)))

(defun parse-rst-stream (payload)
  (+ (* (aref payload 0) 16777216)
     (* (aref payload 1) 65536)
     (* (aref payload 2) 256)
     (aref payload 3)))

;;; ---- GOAWAY ----

(defun make-goaway-frame (last-stream-id error-code &optional (debug-data #()))
  (let* ((base-size 8)
         (debug-len (length debug-data))
         (payload (make-array (+ base-size debug-len) :element-type '(unsigned-byte 8))))
    (setf (aref payload 0) (ldb (byte 8 24) last-stream-id)
          (aref payload 1) (ldb (byte 8 16) last-stream-id)
          (aref payload 2) (ldb (byte 8 8) last-stream-id)
          (aref payload 3) (ldb (byte 8 0) last-stream-id)
          (aref payload 4) (ldb (byte 8 24) error-code)
          (aref payload 5) (ldb (byte 8 16) error-code)
          (aref payload 6) (ldb (byte 8 8) error-code)
          (aref payload 7) (ldb (byte 8 0) error-code))
    (dotimes (i debug-len)
      (setf (aref payload (+ base-size i)) (aref debug-data i)))
    (make-frame :header (make-frame-header
                        :length (length payload)
                        :type +frame-goaway+
                        :flags 0
                        :stream-id 0)
                :payload payload)))

(defun parse-goaway (payload)
  (let ((last-stream-id (+ (* (aref payload 0) 16777216)
                           (* (aref payload 1) 65536)
                           (* (aref payload 2) 256)
                           (aref payload 3)))
        (error-code (+ (* (aref payload 4) 16777216)
                       (* (aref payload 5) 65536)
                       (* (aref payload 6) 256)
                       (aref payload 7))))
    (values (logand last-stream-id #x7FFFFFFF) error-code
            (subseq payload 8))))

;;; ---- DATA frame helpers ----

(defun make-data-frame (stream-id payload &key (end-stream nil) (padded nil))
  (let* ((pad-len (if padded 1 0))  ; simplified: 1 byte padding length
         (flags (logior (if end-stream +flag-end-stream+ 0)
                        (if padded +flag-padded+ 0)))
         (total-len (+ (length payload) (if padded (+ 1 pad-len) 0)))
         (frame-payload (make-array total-len :element-type '(unsigned-byte 8))))
    (if padded
        (progn
          (setf (aref frame-payload 0) pad-len)
          (replace frame-payload payload :start1 1)
          (dotimes (i pad-len)
            (setf (aref frame-payload (+ 1 (length payload) i)) 0)))
        (replace frame-payload payload))
    (make-frame :header (make-frame-header
                        :length total-len
                        :type +frame-data+
                        :flags flags
                        :stream-id stream-id)
                :payload frame-payload)))

(defun parse-data-frame (frame)
  "Returns (values data end-stream-p). Handles PADDED flag."
  (let* ((header (frame-header frame))
         (flags (frame-header-flags header))
         (payload (frame-payload frame))
         (padded (logtest +flag-padded+ flags))
         (end-stream (logtest +flag-end-stream+ flags)))
    (if padded
        (let* ((pad-length (aref payload 0))
               (data-len (- (length payload) 1 pad-length)))
          (values (subseq payload 1 (+ 1 data-len)) end-stream))
        (values payload end-stream))))

;;; ---- HEADERS frame helpers ----

(defun make-headers-frame (stream-id fragment &key (end-stream nil) (end-headers nil)
                                    (priority nil) (padded nil))
  (let* ((flags (logior (if end-stream +flag-end-stream+ 0)
                        (if end-headers +flag-end-headers+ 0)
                        (if padded +flag-padded+ 0)
                        (if priority +flag-priority+ 0)))
         (extra 0)
         (payload (make-array (+ (length fragment) extra) :element-type '(unsigned-byte 8))))
    (replace payload fragment)
    (make-frame :header (make-frame-header
                        :length (length payload)
                        :type +frame-headers+
                        :flags flags
                        :stream-id stream-id)
                :payload payload)))

(defun parse-headers-frame (frame)
  "Returns (values fragment end-stream-p end-headers-p padded-p priority-p).
FRAGMENT is the HPACK header block fragment only: when PADDED is set the
leading Pad Length byte and the trailing padding are removed, and when
PRIORITY is set the five-byte priority field is removed (RFC 9113 6.2).
Callers that fed the raw payload to HPACK lost the first header - usually
:path - whenever a peer set PRIORITY, which Firefox does."
  (let* ((header (frame-header frame))
         (flags (frame-header-flags header))
         (payload (frame-payload frame))
         (len (length payload))
         (padded (logtest +flag-padded+ flags))
         (priority (logtest +flag-priority+ flags))
         (start (cond ((and padded priority) 6)
                      (padded 1)
                      (priority 5)
                      (t 0)))
         (end (if (and padded (plusp len))
                  (max start (- len (aref payload 0)))
                  len)))
    (values (if (or padded priority)
                (if (or (> start end) (> start len)) #() (subseq payload start end))
                payload)
            (logtest +flag-end-stream+ flags)
            (logtest +flag-end-headers+ flags)
            padded
            priority)))

(defun headers-fragment (frame)
  "The HPACK header block fragment of a HEADERS frame, with PADDED and
PRIORITY fields stripped. See PARSE-HEADERS-FRAME."
  (nth-value 0 (parse-headers-frame frame)))

;;; ---- PRIORITY frame ----

(defun make-priority-frame (stream-id exclusive dependency weight)
  (let ((payload (make-array 5 :element-type '(unsigned-byte 8))))
    (setf (aref payload 0) (if exclusive (logior #x80 (ldb (byte 7 24) dependency)) (ldb (byte 7 24) dependency))
          (aref payload 1) (ldb (byte 8 16) dependency)
          (aref payload 2) (ldb (byte 8 8) dependency)
          (aref payload 3) (ldb (byte 8 0) dependency)
          (aref payload 4) (1- weight))
    (make-frame :header (make-frame-header
                        :length 5
                        :type +frame-priority+
                        :flags 0
                        :stream-id stream-id)
                :payload payload)))

(defun parse-priority (payload)
  (let* ((exclusive (logbitp 7 (aref payload 0)))
         (dependency (+ (* (logand (aref payload 0) #x7F) 16777216)
                       (* (aref payload 1) 65536)
                       (* (aref payload 2) 256)
                       (aref payload 3)))
         (weight (1+ (aref payload 4))))
    (values exclusive dependency weight)))

;;; ---- PING frame (already have make-ping-frame, add parse) ----

(defun parse-ping (payload)
  payload)  ; 8 bytes, opaque

;;; ---- CONTINUATION frame ----

(defun make-continuation-frame (stream-id fragment &key (end-headers nil))
  (make-frame :header (make-frame-header
                      :length (length fragment)
                      :type +frame-continuation+
                      :flags (if end-headers +flag-end-headers+ 0)
                      :stream-id stream-id)
              :payload fragment))

(defun parse-continuation-frame (frame)
  (values (frame-payload frame)
          (logtest +flag-end-headers+ (frame-header-flags (frame-header frame)))))

;;; ---- Utility: parse multiple frames ----

(defun parse-frames (octets &key (start 0) (end nil))
  "Parse all frames in OCTETS. Returns list of (frame . consumed) ... actually returns list of frames."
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
;;; ---- HTTP/2 Error Codes (RFC 9113 Section 7) ----
(defconstant +error-no-error+            #x0)
(defconstant +error-protocol-error+      #x1)
(defconstant +error-internal-error+      #x2)
(defconstant +error-flow-control-error+  #x3)
(defconstant +error-settings-timeout+    #x4)
(defconstant +error-stream-closed+       #x5)
(defconstant +error-frame-size-error+    #x6)
(defconstant +error-refused-stream+      #x7)
(defconstant +error-cancel+              #x8)
(defconstant +error-compression-error+   #x9)
(defconstant +error-connect-error+       #xa)
(defconstant +error-enhance-your-calm+   #xb)
(defconstant +error-inadequate-security+ #xc)
(defconstant +error-http-1-1-required+   #xd)

;;; ---- Compat helpers for pesekey migration ----
(defun encode-goaway (last-stream-id error-code &optional (debug-data nil))
  "Balkort-compat: serialize a GOAWAY frame. Returns octets."
  (serialize-frame (make-goaway-frame last-stream-id error-code
                                      (or debug-data (make-array 0 :element-type '(unsigned-byte 8))))))

(defun encode-settings (&optional (settings-alist nil))
  "Balkort-compat: serialize a SETTINGS frame (not ACK). Returns octets."
  (serialize-frame (make-settings-frame settings-alist)))

(defun encode-push-promise-frame (stream-id promised-stream-id header-block &optional (end-headers t))
  "Build and serialize a PUSH_PROMISE frame (RFC 9113 6.6)."
  (let* ((payload-len (+ 4 (length header-block)))
         (payload (make-array payload-len :element-type '(unsigned-byte 8)))
         (flags (if end-headers +flag-end-headers+ 0)))
    (setf (aref payload 0) (logand #x7f (ash promised-stream-id -24)))
    (setf (aref payload 1) (logand #xff (ash promised-stream-id -16)))
    (setf (aref payload 2) (logand #xff (ash promised-stream-id -8)))
    (setf (aref payload 3) (logand #xff promised-stream-id))
    (replace payload header-block :start1 4)
    (serialize-frame
     (make-frame :header (make-frame-header :length payload-len
                                            :type +frame-push-promise+
                                            :flags flags
                                            :stream-id stream-id)
                 :payload payload))))


(eval-when (:load-toplevel :execute)
  (export '(+error-no-error+ +error-protocol-error+ +error-internal-error+
            +error-flow-control-error+ +error-settings-timeout+
            +error-stream-closed+ +error-frame-size-error+
            +error-refused-stream+ +error-cancel+ +error-compression-error+
            +error-connect-error+ +error-enhance-your-calm+
            +error-inadequate-security+ +error-http-1-1-required+
            encode-goaway encode-settings encode-push-promise-frame)
          (find-package :cl-http2-codec)))
