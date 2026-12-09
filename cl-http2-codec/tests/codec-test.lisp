(in-package #:cl-user)

(defpackage #:cl-http2-codec-tests
  (:use #:cl #:fiveam #:cl-http2-codec))

(in-package #:cl-http2-codec-tests)

(def-suite h2-codec-test-suite :description "HTTP/2 codec tests")
(in-suite h2-codec-test-suite)

(defun octets (lst) (coerce lst '(simple-array (unsigned-byte 8) (*))))
(defun octets= (a b) (and (= (length a) (length b)) (every #'= a b)))

;;; ---- Frame round-trip ----

(test frame-roundtrip-data
  "DATA frame round-trips through parse/serialize."
  (let* ((payload (coerce '(1 2 3 4) '(simple-array (unsigned-byte 8) (*))))
         (f (make-frame :header (make-frame-header :length 4 :type +frame-data+ :flags +flag-end-stream+ :stream-id 3)
                        :payload payload))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (is (= 4 (frame-header-length (frame-header parsed))))
    (is (= +frame-data+ (frame-header-type (frame-header parsed))))
    (is (logtest +flag-end-stream+ (frame-header-flags (frame-header parsed))))
    (is (= 3 (frame-header-stream-id (frame-header parsed))))
    (is (octets= payload (frame-payload parsed)))))

(test frame-roundtrip-settings
  "SETTINGS frame round-trips."
  (let* ((f (make-settings-frame '((1 . 4096) (4 . 65535))))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (is (= +frame-settings+ (frame-header-type (frame-header parsed))))
    (let ((settings (parse-settings (frame-payload parsed))))
      (is (= 2 (length settings)))
      (is (= 4096 (cdr (assoc 1 settings))))
      (is (= 65535 (cdr (assoc 4 settings)))))))

(test frame-roundtrip-window-update
  (let* ((f (make-window-update-frame 5 1024))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (is (= 5 (frame-header-stream-id (frame-header parsed))))
    (is (= 1024 (parse-window-update (frame-payload parsed))))))

(test frame-roundtrip-ping
  (let* ((data (coerce '(1 2 3 4 5 6 7 8) '(simple-array (unsigned-byte 8) (*))))
         (f (make-ping-frame data :ack t))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (is (= +frame-ping+ (frame-header-type (frame-header parsed))))
    (is (logtest +flag-ack+ (frame-header-flags (frame-header parsed))))
    (is (octets= data (frame-payload parsed)))))

(test frame-roundtrip-goaway
  (let* ((f (make-goaway-frame 3 0))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (is (= +frame-goaway+ (frame-header-type (frame-header parsed))))
    (multiple-value-bind (ls ec debug) (parse-goaway (frame-payload parsed))
      (is (= 3 ls))
      (is (= 0 ec))
      (is (= 0 (length debug))))))

(test frame-roundtrip-rst-stream
  (let* ((f (make-rst-stream-frame 7 8))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (is (= +frame-rst-stream+ (frame-header-type (frame-header parsed))))
    (is (= 8 (parse-rst-stream (frame-payload parsed))))))

(test parse-incomplete-frame
  "Incomplete frame returns nil."
  (let ((oct (coerce '(0 0 5) '(simple-array (unsigned-byte 8) (*)))))
    (multiple-value-bind (f consumed) (parse-frame oct)
      (is (null f))
      (is (= 0 consumed)))))

(test parse-multiple-frames
  "Parse multiple frames from a buffer."
  (let* ((f1 (make-ping-frame (coerce '(1 2 3 4 5 6 7 8) '(simple-array (unsigned-byte 8) (*)))))
         (f2 (make-ping-frame (coerce '(8 7 6 5 4 3 2 1) '(simple-array (unsigned-byte 8) (*)))))
         (buf (concatenate '(simple-array (unsigned-byte 8) (*)) (serialize-frame f1) (serialize-frame f2)))
         (frames (parse-frames buf)))
    (is (= 2 (length frames)))
    (is (= +frame-ping+ (frame-header-type (frame-header (first frames)))))))

;;; ---- Stream states ----

(test stream-state-names
  (is (string= "IDLE" (stream-state-name +stream-idle+)))
  (is (string= "OPEN" (stream-state-name +stream-open+)))
  (is (string= "CLOSED" (stream-state-name +stream-closed+))))

(test make-stream
  (let ((s (make-http2-stream :id 3 :state +stream-open+)))
    (is (= 3 (http2-stream-id s)))
    (is (= +stream-open+ (http2-stream-state s)))))

(test settings-roundtrip
  (let ((s (make-settings :header-table-size 8192 :initial-window-size 131072 :max-frame-size 32768)))
    (let ((alist (settings-to-alist s)))
      (let ((s2 (make-settings)))
        (apply-settings s2 alist)
        (is (= 8192 (settings-header-table-size s2)))
        (is (= 131072 (settings-initial-window-size s2)))
        (is (= 32768 (settings-max-frame-size s2)))))))

;;; ---- HPACK ----

(test hpack-integer-roundtrip
  (let* ((enc (hpack-encode-integer 1337 5))
         (val (hpack-decode-integer enc 5)))
    (is (= 1337 val))))

(test hpack-integer-small
  (let* ((enc (hpack-encode-integer 10 5))
         (val (hpack-decode-integer enc 5)))
    (is (= 10 val))))

(test hpack-string-roundtrip
  (let* ((enc (hpack-encode-string "hello"))
         (val (hpack-decode-string enc)))
    (is (string= "hello" val))))

(test hpack-huffman-roundtrip
  (let* ((encoded (hpack-huffman-encode "www.example.com"))
         (decoded (hpack-huffman-decode encoded)))
    (is (string= "www.example.com" (map 'string #'code-char decoded)))))

(test hpack-huffman-rfc7541-vector
  "RFC 7541 Appendix C.4.1: www.example.com in Huffman form."
  (is (octets= (octets '(#xf1 #xe3 #xc2 #xe5 #xf2 #x3a #x6b
                         #xa0 #xab #x90 #xf4 #xff))
               (hpack-huffman-encode "www.example.com"))))

(test hpack-decode-rfc7541-c41
  "RFC 7541 Appendix C.4.1 request header block."
  (let ((decoded (hpack-decode (make-hpack-decoder)
                               (octets '(#x82 #x86 #x84 #x41 #x8c
                                         #xf1 #xe3 #xc2 #xe5 #xf2 #x3a #x6b
                                         #xa0 #xab #x90 #xf4 #xff)))))
    (is (equal '((":method" . "GET")
                 (":scheme" . "http")
                 (":path" . "/")
                 (":authority" . "www.example.com"))
               decoded))))

(test hpack-encode-decode-huffman
  (let* ((enc (make-hpack-encoder :huffman t))
         (dec (make-hpack-decoder))
         (headers '(("x-custom" . "value with spaces")
                    (":path" . "/some/long/path")))
         (decoded (hpack-decode dec (hpack-encode enc headers))))
    (is (equal headers decoded))))

(test hpack-sensitive-header-never-indexed
  (let* ((enc (make-hpack-encoder))
         (dec (make-hpack-decoder))
         (block (hpack-encode enc '(("authorization" . "secret"))))
         (decoded (hpack-decode dec block)))
    ;; Literal never indexed: the high nibble of the first field is 0x10.
    (is (= #x10 (logand (aref block 0) #xF0)))
    (is (equal '(("authorization" . "secret")) decoded))
    (is (zerop (length (cl-http2-codec::hpack-dynamic-table-entries
                        (hpack-encoder-dynamic-table enc)))))))

(test hpack-static-table
  "The table is RFC 7541 Appendix A, 1-indexed.  These expectations used to be
shifted by one (entry 2 for :authority, entry 9 for :status 200), which is not
what the RFC says and not what the table holds."
  (is (equal '(":authority" . "") (static-table-entry 1)))
  (is (equal '(":method" . "GET") (static-table-entry 2)))
  (is (equal '(":status" . "200") (static-table-entry 8)))
  (is (null (static-table-entry 62))))

(test hpack-encode-decode-indexed
  "Encode and decode an indexed header (exact static match)."
  (let* ((enc (make-hpack-encoder))
         (dec (make-hpack-decoder))
         (headers '((":method" . "GET")))
         (encoded (hpack-encode enc headers))
         (decoded (hpack-decode dec encoded)))
    (is (= 1 (length decoded)))
    (is (string= ":method" (car (first decoded))))
    (is (string= "GET" (cdr (first decoded))))))

(test hpack-encode-decode-literal
  "Encode and decode a literal header (new name)."
  (let* ((enc (make-hpack-encoder))
         (dec (make-hpack-decoder))
         (headers '(("x-custom" . "value123")))
         (encoded (hpack-encode enc headers))
         (decoded (hpack-decode dec encoded)))
    (is (= 1 (length decoded)))
    (is (string= "x-custom" (car (first decoded))))
    (is (string= "value123" (cdr (first decoded))))))

(test hpack-encode-decode-multiple
  "Encode and decode multiple headers."
  (let* ((enc (make-hpack-encoder))
         (dec (make-hpack-decoder))
         (headers '((":method" . "GET") (":path" . "/") ("x-foo" . "bar")))
         (encoded (hpack-encode enc headers))
         (decoded (hpack-decode dec encoded)))
    (is (= 3 (length decoded)))
    (is (string= "GET" (cdr (assoc ":method" decoded :test #'string=))))
    (is (string= "/" (cdr (assoc ":path" decoded :test #'string=))))
    (is (string= "bar" (cdr (assoc "x-foo" decoded :test #'string=))))))

(test hpack-dynamic-table-indexing
  "A header added to dynamic table can be referenced by index on next encode."
  (let* ((enc (make-hpack-encoder))
         (dec (make-hpack-decoder))
         (headers1 '(("x-token" . "abc")))
         (encoded1 (hpack-encode enc headers1))
         (decoded1 (hpack-decode dec encoded1))
         ;; Encode same header again - should use dynamic index
         (headers2 '(("x-token" . "abc")))
         (encoded2 (hpack-encode enc headers2))
         (decoded2 (hpack-decode dec encoded2)))
    (is (= 1 (length decoded1)))
    (is (= 1 (length decoded2)))
    (is (string= "abc" (cdr (first decoded2))))))

;;; ---- HPACK dynamic index boundaries ----
;;; RFC 7541 5.1: a value that does not fit its prefix is written with the
;;; prefix bits all ones, then base-128 continuation bytes. The encoder used
;;; to write (value & mask) into the first byte instead, which truncates the
;;; index: the peer reads a different field, or consumes the next field's
;;; first byte as a continuation and loses sync. Firefox reported the latter
;;; as COMPRESSION_ERROR (GOAWAY code 9) once the dynamic table held enough
;;; entries for an index to reach 127.

(defun hpack-test-fill-table (table count)
  "Add TARGET first, then COUNT newer entries, so TARGET sits deep enough
for its index to cross the prefix boundary."
  (cl-http2-codec::dynamic-table-add table "target" "v")
  (dotimes (i count)
    (cl-http2-codec::dynamic-table-add
     table
     (format nil "n~D" i)
     (format nil "v~D" i)))
  table)

(defun hpack-test-target-index (encoder)
  (let ((entries (cl-http2-codec::hpack-dynamic-table-entries
                  (hpack-encoder-dynamic-table encoder))))
    (loop for i from 0 below (length entries)
          when (equal (nth i entries) '("target" . "v"))
            return (+ 62 i))))

(defun hpack-test-roundtrip (headers filler)
  "Fill both tables identically, then encode HEADERS and decode the block.
Both sides see the same dynamic table state, which is what a real exchange
produces after the literals that built the table have been decoded."
  (let* ((enc (make-hpack-encoder))
         (dec (make-hpack-decoder)))
    (hpack-test-fill-table (hpack-encoder-dynamic-table enc) filler)
    (hpack-test-fill-table (hpack-decoder-dynamic-table dec) filler)
    (let ((idx (hpack-test-target-index enc)))
      (values (hpack-decode dec (hpack-encode enc headers)) idx))))

(test hpack-indexed-field-large-dynamic-index
  "An indexed field with a dynamic index above 127 keeps its value."
  (multiple-value-bind (decoded idx)
      (hpack-test-roundtrip '(("target" . "v")) 100)
    (is (= 162 idx))
    (is (equal '(("target" . "v")) decoded))))

(test hpack-indexed-field-prefix-boundary
  "Index 127 exactly: the prefix is all ones and a 0x00 continuation."
  (multiple-value-bind (decoded idx)
      (hpack-test-roundtrip '(("target" . "v")) 65)
    (is (= 127 idx))
    (is (equal '(("target" . "v")) decoded))))

(test hpack-literal-name-large-dynamic-index
  "A literal name index above 63 keeps the name."
  (multiple-value-bind (decoded idx)
      (hpack-test-roundtrip '(("target" . "other")) 1)
    (is (= 63 idx))
    (is (equal '(("target" . "other")) decoded))))

;;; ---- HPACK dynamic table size updates ----
;;; RFC 7541 4.2: a decoder starts with a 4096-octet table. The peer's
;;; SETTINGS_HEADER_TABLE_SIZE permits a larger table but does not move the
;;; decoder's table; the encoder must signal the change with a Dynamic Table
;;; Size Update at the start of the next header block. Raising the encoder's
;;; table silently made it reference indices the decoder had evicted, which
;;; Firefox closed the connection over (COMPRESSION_ERROR, GOAWAY code 9).

(test hpack-encoder-signals-initial-large-table
  "An encoder built for a larger table signals it before the first field."
  (let* ((enc (make-hpack-encoder :max-dynamic-table-size 65536))
         (dec (make-hpack-decoder))     ; peer default: 4096
         (block (hpack-encode enc '(("x-test" . "v"))))
         (decoded (hpack-decode dec block)))
    ;; 65536 with a 5-bit prefix: 0x3F, then 0xE1 0xFF 0x03.
    (is (octets= (octets '(#x3F #xE1 #xFF #x03)) (subseq block 0 4)))
    (is (= 65536 (hpack-dynamic-table-max-size
                  (hpack-decoder-dynamic-table dec))))
    (is (equal '(("x-test" . "v")) decoded))))

(test hpack-encoder-no-update-at-default
  "An encoder that keeps the default 4096 sends no size update."
  (let* ((enc (make-hpack-encoder))
         (block (hpack-encode enc '((":method" . "GET")))))
    (is (= #x82 (aref block 0)))))

(test hpack-encoder-signals-later-size-change
  "A size change after construction is signaled once, on the next block."
  (let* ((enc (make-hpack-encoder))
         (dec (make-hpack-decoder))
         (first (hpack-encode enc '(("x-a" . "1"))))
         (decoded1 (hpack-decode dec first)))
    (hpack-encoder-set-max-size enc 65536)
    (let* ((second (hpack-encode enc '(("x-b" . "2"))))
           (decoded2 (hpack-decode dec second)))
      (is (equal '(("x-a" . "1")) decoded1))
      (is (octets= (octets '(#x3F #xE1 #xFF #x03)) (subseq second 0 4)))
      (is (equal '(("x-b" . "2")) decoded2))
      (is (= 65536 (hpack-dynamic-table-max-size
                    (hpack-decoder-dynamic-table dec))))
      ;; The update is not repeated on the block after it.
      (let ((third (hpack-encode enc '(("x-c" . "3")))))
        (is (not (= #x20 (logand (aref third 0) #xE0))))))))

(test hpack-encoder-signals-shrink-then-grow
  "A table that shrank and grew again signals the small size, then the new one."
  (let* ((enc (make-hpack-encoder :max-dynamic-table-size 65536))
         (dec (make-hpack-decoder))
         (decoded1 (hpack-decode dec (hpack-encode enc '(("x-one" . "1"))))))
    (hpack-encoder-set-max-size enc 0)
    (hpack-encoder-set-max-size enc 4096)
    (let* ((block (hpack-encode enc '(("x-two" . "2"))))
           (decoded2 (hpack-decode dec block)))
      (is (equal '(("x-one" . "1")) decoded1))
      ;; 0x20 is update(0); 0x3F 0xE1 0x1F is update(4096).
      (is (octets= (octets '(#x20 #x3F #xE1 #x1F)) (subseq block 0 4)))
      (is (equal '(("x-two" . "2")) decoded2))
      (is (= 4096 (hpack-dynamic-table-max-size
                   (hpack-decoder-dynamic-table dec)))))))

(test hpack-encoder-signaled-table-can-be-indexed
  "Entries the decoder would have evicted stay addressable after the update."
  (let* ((enc (make-hpack-encoder :max-dynamic-table-size 65536))
         (dec (make-hpack-decoder))     ; peer default: 4096
         (headers (loop for i below 90
                        collect (cons (format nil "x-h~D" i)
                                      (format nil "v~D" i)))))
    ;; The first block carries the update and fills a table larger than the
    ;; decoder's default; the second references every entry by index.
    (is (equal headers (hpack-decode dec (hpack-encode enc headers))))
    (is (= 65536 (hpack-dynamic-table-max-size
                  (hpack-decoder-dynamic-table dec))))
    (is (equal headers (hpack-decode dec (hpack-encode enc headers))))))

(test data-frame-roundtrip
  "DATA frame with padding round-trips."
  (let* ((payload (coerce '(10 20 30) '(simple-array (unsigned-byte 8) (*))))
         (f (make-data-frame 3 payload :end-stream t))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (multiple-value-bind (data es) (parse-data-frame parsed)
      (is (octets= payload data))
      (is (eq t es)))))

(test headers-frame-roundtrip
  "HEADERS frame flags round-trip."
  (let* ((frag (coerce '(1 2 3) '(simple-array (unsigned-byte 8) (*))))
         (f (make-headers-frame 5 frag :end-stream t :end-headers t))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (multiple-value-bind (frag2 es eh padded priority) (parse-headers-frame parsed)
      (is (octets= frag frag2))
      (is (eq t es))
      (is (eq t eh))
      (is (eq nil padded))
      (is (eq nil priority)))))

(test headers-frame-strips-priority
  "A HEADERS frame with PRIORITY hides its five priority bytes from HPACK.
Firefox sets this flag; feeding the raw payload to HPACK used to swallow the
start of the header block, and :path fell back to /."
  (let* ((frag (octets '(1 2 3)))
         (payload (octets '(0 0 0 0 15 1 2 3)))
         (f (make-frame :header (make-frame-header
                                 :length (length payload)
                                 :type +frame-headers+
                                 :flags (logior +flag-end-headers+ +flag-priority+)
                                 :stream-id 5)
                        :payload payload)))
    (multiple-value-bind (f2 es eh padded priority) (parse-headers-frame f)
      (is (octets= frag f2))
      (is (eq nil es))
      (is (eq t eh))
      (is (eq nil padded))
      (is (eq t priority)))
    (is (octets= frag (headers-fragment f)))))

(test headers-frame-strips-padding-and-priority
  "PADDED and PRIORITY are both stripped, pad length included."
  (let* ((frag (octets '(1 2 3)))
         ;; pad length 2, five priority bytes, fragment, two padding bytes
         (payload (octets '(2 0 0 0 0 15 1 2 3 0 0)))
         (f (make-frame :header (make-frame-header
                                 :length (length payload)
                                 :type +frame-headers+
                                 :flags (logior +flag-end-headers+
                                                +flag-padded+
                                                +flag-priority+)
                                 :stream-id 5)
                        :payload payload)))
    (multiple-value-bind (f2 es eh padded priority) (parse-headers-frame f)
      (declare (ignore es eh))
      (is (octets= frag f2))
      (is (eq t padded))
      (is (eq t priority)))
    (is (octets= frag (headers-fragment f)))))

(test priority-frame-roundtrip
  (let* ((f (make-priority-frame 3 t 1 16))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (multiple-value-bind (ex dep w) (parse-priority (frame-payload parsed))
      (is (eq t ex))
      (is (= 1 dep))
      (is (= 16 w)))))

(test continuation-frame-roundtrip
  (let* ((frag (coerce '(10 20) '(simple-array (unsigned-byte 8) (*))))
         (f (make-continuation-frame 3 frag :end-headers t))
         (bytes (serialize-frame f))
         (parsed (parse-frame bytes)))
    (is (not (null parsed)))
    (is (= +frame-continuation+ (frame-header-type (frame-header parsed))))
    (multiple-value-bind (f2 eh) (parse-continuation-frame parsed)
      (is (octets= frag f2))
      (is (eq t eh)))))