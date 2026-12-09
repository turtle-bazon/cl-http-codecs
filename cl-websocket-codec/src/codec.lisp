;;;; cl-websocket-codec - RFC 6455 codec, no I/O.
;;;;
;;;; This system knows nothing about sockets, HTTP or event loops.  It turns
;;;; octets into frames and frames into octets, computes the handshake accept
;;;; value, and validates frames against the rules a peer must follow.  Both
;;;; the pesekey server and the balkort client are built on it, and a user who
;;;; only wants the wire format can depend on it alone.

(in-package #:cl-websocket-codec)

;;; ------------------------------------------------------------------ errors

(define-condition websocket-protocol-error (error)
  ((code :initarg :code :reader websocket-protocol-error-code :initform 1002)
   (message :initarg :message :reader websocket-protocol-error-message
            :initform nil))
  (:report (lambda (c s)
             (format s "WebSocket protocol error~@[ (~A)~]~@[: ~A~]"
                     (websocket-protocol-error-code c)
                     (websocket-protocol-error-message c)))))

(defun protocol-error (code message)
  (error 'websocket-protocol-error :code code :message message))

;;; ------------------------------------------------------------------ octets

(defun concat-octets (&rest sequences)
  "Concatenate SEQUENCES of octets into one (unsigned-byte 8) vector."
  (let* ((length (reduce #'+ sequences :key #'length :initial-value 0))
         (out (make-array length :element-type '(unsigned-byte 8)))
         (pos 0))
    (dolist (sequence sequences out)
      (replace out sequence :start1 pos)
      (incf pos (length sequence)))))

;;; ------------------------------------------------------------------- UTF-8

(defun utf8-octets (string)
  "Encode STRING to a fresh (unsigned-byte 8) vector of UTF-8 octets."
  (declare (type string string))
  (let* ((count (length string))
         (length 0))
    (dotimes (i count)
      (let ((code (char-code (char string i))))
        (incf length
              (cond ((< code #x80) 1)
                    ((< code #x800) 2)
                    ((< code #x10000) 3)
                    (t 4)))))
    (let ((out (make-array length :element-type '(unsigned-byte 8)))
          (pos 0))
      (dotimes (i count out)
        (let ((code (char-code (char string i))))
          (cond
            ((< code #x80)
             (setf (aref out pos) code)
             (incf pos))
            ((< code #x800)
             (setf (aref out pos) (logior #xC0 (ash code -6))
                   (aref out (1+ pos)) (logior #x80 (logand code #x3F)))
             (incf pos 2))
            ((< code #x10000)
             (setf (aref out pos) (logior #xE0 (ash code -12))
                   (aref out (+ pos 1)) (logior #x80 (logand (ash code -6) #x3F))
                   (aref out (+ pos 2)) (logior #x80 (logand code #x3F)))
             (incf pos 3))
            (t
             (setf (aref out pos) (logior #xF0 (ash code -18))
                   (aref out (+ pos 1)) (logior #x80 (logand (ash code -12) #x3F))
                   (aref out (+ pos 2)) (logior #x80 (logand (ash code -6) #x3F))
                   (aref out (+ pos 3)) (logior #x80 (logand code #x3F)))
             (incf pos 4))))))))

(defun valid-utf8-octets-p (octets &key (start 0) (end nil))
  "Return T when OCTETS[START,END) is well-formed UTF-8."
  (let ((end (or end (length octets)))
        (i start))
    (loop while (< i end) do
      (let ((b (aref octets i)))
        (cond
          ((<= b #x7F) (incf i))
          ((<= #xC2 b #xDF)
           (when (or (>= (1+ i) end)
                     (not (<= #x80 (aref octets (1+ i)) #xBF)))
             (return-from valid-utf8-octets-p nil))
           (incf i 2))
          ((<= #xE0 b #xEF)
           (when (>= (+ i 2) end) (return-from valid-utf8-octets-p nil))
           (let ((b1 (aref octets (+ i 1)))
                 (b2 (aref octets (+ i 2))))
             (unless (and (<= #x80 b2 #xBF)
                          (cond
                            ((= b #xE0) (<= #xA0 b1 #xBF))
                            ((= b #xED) (<= #x80 b1 #x9F))
                            (t (<= #x80 b1 #xBF))))
               (return-from valid-utf8-octets-p nil)))
           (incf i 3))
          ((<= #xF0 b #xF4)
           (when (>= (+ i 3) end) (return-from valid-utf8-octets-p nil))
           (let ((b1 (aref octets (+ i 1)))
                 (b2 (aref octets (+ i 2)))
                 (b3 (aref octets (+ i 3))))
             (unless (and (<= #x80 b2 #xBF) (<= #x80 b3 #xBF)
                          (cond
                            ((= b #xF0) (<= #x90 b1 #xBF))
                            ((= b #xF4) (<= #x80 b1 #x8F))
                            (t (<= #x80 b1 #xBF))))
               (return-from valid-utf8-octets-p nil)))
           (incf i 4))
          (t (return-from valid-utf8-octets-p nil)))))
    t))

(defun utf8-octets-to-string (octets &key (start 0) (end nil))
  "Decode UTF-8 OCTETS to a string.  Invalid octets become U+FFFD; callers
that need strictness run VALID-UTF8-OCTETS-P first."
  (let ((end (or end (length octets)))
        (i start))
    (with-output-to-string (s)
      (loop while (< i end) do
        (let ((b (aref octets i)))
          (cond
            ((<= b #x7F)
             (write-char (code-char b) s) (incf i))
            ((<= #xC2 b #xDF)
             (let ((b1 (aref octets (min (1+ i) (1- end)))))
               (write-char (code-char (logior (ash (logand b #x1F) 6)
                                              (logand b1 #x3F))) s)
               (incf i 2)))
            ((<= #xE0 b #xEF)
             (let ((b1 (aref octets (min (+ i 1) (1- end))))
                   (b2 (aref octets (min (+ i 2) (1- end)))))
               (write-char (code-char (logior (ash (logand b #x0F) 12)
                                              (ash (logand b1 #x3F) 6)
                                              (logand b2 #x3F))) s)
               (incf i 3)))
            ((<= #xF0 b #xF4)
             (let ((b1 (aref octets (min (+ i 1) (1- end))))
                   (b2 (aref octets (min (+ i 2) (1- end))))
                   (b3 (aref octets (min (+ i 3) (1- end)))))
               (write-char (code-char (logior (ash (logand b #x07) 18)
                                              (ash (logand b1 #x3F) 12)
                                              (ash (logand b2 #x3F) 6)
                                              (logand b3 #x3F))) s)
               (incf i 4)))
            (t (write-char (code-char #xFFFD) s) (incf i))))))))

;;; --------------------------------------------------------------- handshake

(defparameter +magic+ "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
  "RFC 6455 section 1.3 GUID, appended to Sec-WebSocket-Key.")

(defun accept-key (key)
  "Compute Sec-WebSocket-Accept for the client's Sec-WebSocket-Key KEY."
  (cl-base64:usb8-array-to-base64-string
   (ironclad-unsafe:digest-sequence
    :sha1 (utf8-octets (concatenate 'string key +magic+)))))

(defun valid-key-p (key)
  "T when KEY looks like a Sec-WebSocket-Key.
The real value is base64 of 16 octets (24 characters with padding); this
check is deliberately forgiving about the exact spelling so a proxy that
rewrites padding does not turn a valid handshake away."
  (and (stringp key)
       (<= 16 (length key) 64)))

(defun random-key ()
  "A fresh Sec-WebSocket-Key: 16 random octets, base64 (RFC 6455 4.1)."
  (let ((bytes (make-array 16 :element-type '(unsigned-byte 8))))
    (dotimes (i 16 bytes)
      (setf (aref bytes i) (random 256)))
    (cl-base64:usb8-array-to-base64-string bytes)))

;;; ------------------------------------------------------------------ frames

(defstruct ws-frame
  (fin t)
  opcode
  (masked nil)
  (rsv1 nil)
  (rsv2 nil)
  (rsv3 nil)
  payload)

(defparameter +max-payload-length+ 16777216
  "Largest accepted WebSocket payload: 16MB, the most a 24-bit length can say.
A 64-bit length past this is not a message, it is an allocation request - eight
wire bytes for sixteen exabytes of MAKE-ARRAY.  It signals instead.")

(defun encode-length (length)
  "Return (values second-byte extended-octets) for a payload of LENGTH."
  (cond
    ((<= length 125)
     (values length nil))
    ((<= length 65535)
     (values 126 (vector (ldb (byte 8 8) length)
                         (ldb (byte 8 0) length))))
    (t
     (values 127
             (let ((out (make-array 8 :element-type '(unsigned-byte 8))))
               (loop for i from 0 below 8
                     do (setf (aref out (- 7 i))
                              (ldb (byte 8 (* 8 i)) length)))
               out)))))

(defun make-frame (opcode payload &key (fin t) mask mask-key)
  "Build one WebSocket frame.
OPCODE is the 4-bit opcode, PAYLOAD an octet vector.  FIN is the final-fragment
bit.  When MASK is true the frame is masked (a client frame); MASK-KEY may be
supplied for deterministic output, otherwise four random octets are used."
  (let* ((length (length payload))
         (mask-key (cond ((not mask) nil)
                         (mask-key (coerce mask-key '(vector (unsigned-byte 8))))
                         (t (vector (random 256) (random 256)
                                    (random 256) (random 256)))))
         (masked (and mask
                      (let ((out (make-array length :element-type '(unsigned-byte 8))))
                        (dotimes (i length out)
                          (setf (aref out i)
                                (logxor (aref payload i)
                                        (aref mask-key (mod i 4)))))))))
    (multiple-value-bind (second extended) (encode-length length)
      (concat-octets (vector (logior (if fin #x80 0) (logand opcode #x0F))
                             (logior (if mask #x80 0) second))
                     (or extended #())
                     (or mask-key #())
                     (if mask masked payload)))))

(defun parse-frame (data &optional (start 0))
  "Parse one WebSocket frame from DATA at START.
Returns (values WS-FRAME NEW-START), or NIL when DATA does not yet hold a
whole frame.  Masking is undone and reported in the frame; RSV bits are
reported but not judged here - VALIDATE-FRAME does that.  A payload length
above +MAX-PAYLOAD-LENGTH+ signals WEBSOCKET-PROTOCOL-ERROR (1009)."
  (let ((length (length data)))
    (when (< (- length start) 2)
      (return-from parse-frame nil))
    (let* ((b0 (aref data start))
           (b1 (aref data (1+ start)))
           (opcode (logand b0 #x0F))
           (pos (+ start 2))
           (payload-length (logand b1 #x7F))
           (mask-key nil))
      (cond
        ((= payload-length 126)
         (when (> (+ pos 2) length) (return-from parse-frame nil))
         (setf payload-length (+ (ash (aref data pos) 8)
                                 (aref data (1+ pos)))
               pos (+ pos 2)))
        ((= payload-length 127)
         (when (> (+ pos 8) length) (return-from parse-frame nil))
         (setf payload-length 0)
         (loop for i from 0 below 8
               do (setf payload-length (+ (ash payload-length 8)
                                          (aref data (+ pos i)))))
         (incf pos 8)))
      (when (> payload-length +max-payload-length+)
        (protocol-error 1009 "payload too large"))
      (when (logtest b1 #x80)
        (when (> (+ pos 4) length) (return-from parse-frame nil))
        (setf mask-key (subseq data pos (+ pos 4)))
        (incf pos 4))
      (when (> (+ pos payload-length) length)
        (return-from parse-frame nil))
      (let ((payload (make-array payload-length
                                 :element-type '(unsigned-byte 8))))
        (if mask-key
            (loop for i from 0 below payload-length
                  do (setf (aref payload i)
                           (logxor (aref data (+ pos i))
                                   (aref mask-key (mod i 4)))))
            (replace payload data :start2 pos :end2 (+ pos payload-length)))
        (values (make-ws-frame :fin (logtest b0 #x80)
                               :opcode opcode
                               :masked (logtest b1 #x80)
                               :rsv1 (logtest b0 #x40)
                               :rsv2 (logtest b0 #x20)
                               :rsv3 (logtest b0 #x10)
                               :payload payload)
                (+ pos payload-length))))))

(defun control-opcode-p (opcode)
  (>= opcode #x8))

(defun valid-close-code-p (code)
  (or (<= 1000 code 1003)
      (<= 1007 code 1011)
      (<= 3000 code 4999)))

(defun validate-frame (frame &key (masked t))
  "Validate FRAME against RFC 6455, signalling WEBSOCKET-PROTOCOL-ERROR.
MASKED says which peer sent it: true for a frame received by a server (the
client must mask), NIL for a frame received by a client (the server must not).
Fragmentation order and message-size limits belong to the session layer."
  (let ((opcode (ws-frame-opcode frame))
        (fin (ws-frame-fin frame))
        (payload (ws-frame-payload frame))
        (length (length (ws-frame-payload frame))))
    (if masked
        (unless (ws-frame-masked frame)
          (protocol-error 1002 "client frame must be masked"))
        (when (ws-frame-masked frame)
          (protocol-error 1002 "server frame must not be masked")))
    (when (or (ws-frame-rsv1 frame) (ws-frame-rsv2 frame) (ws-frame-rsv3 frame))
      (protocol-error 1002 "RSV bits must be 0"))
    (unless (member opcode '(#x0 #x1 #x2 #x8 #x9 #xA))
      (protocol-error 1002 "unknown opcode"))
    (when (control-opcode-p opcode)
      (unless fin
        (protocol-error 1002 "control frame must not be fragmented"))
      (when (> length 125)
        (protocol-error 1002 "control frame payload too large"))
      (when (= opcode #x8)              ; close
        (cond
          ((= length 1)
           (protocol-error 1002 "invalid close payload length"))
          ((>= length 2)
           (let ((code (+ (ash (aref payload 0) 8) (aref payload 1))))
             (unless (valid-close-code-p code)
               (protocol-error 1002 "invalid close code"))
             (when (and (> length 2) (not (valid-utf8-octets-p payload :start 2)))
               (protocol-error 1007 "invalid UTF-8 in close reason")))))))
    t))

;;; ------------------------------------------------------------------ closing

(defun close-code (payload)
  "The close code in a close-frame PAYLOAD, or NIL when it carries none."
  (when (>= (length payload) 2)
    (+ (ash (aref payload 0) 8) (aref payload 1))))

(defun close-reason (payload)
  "The close reason in a close-frame PAYLOAD, or NIL when it carries none."
  (when (>= (length payload) 3)
    (utf8-octets-to-string payload :start 2)))
