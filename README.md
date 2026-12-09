# cl-http-codecs

Wire-format codecs for HTTP/1.1, HTTP/2, HTTP/3 and WebSocket, in portable
Common Lisp.  The systems do no I/O: they turn octets into messages and
messages into octets.  You bring the socket, TLS stack, or event loop.

The four systems are independent and keep their own ASDF and package names:

| System              | What it does                                      |
| ------------------- | ------------------------------------------------- |
| `cl-http1-codec`    | HTTP/1.1 requests, responses and streaming parser |
| `cl-http2-codec`    | HTTP/2 frames, HPACK and stream state             |
| `cl-http3-codec`    | HTTP/3 frames, QPACK and QUIC varints             |
| `cl-websocket-codec`| RFC 6455 handshake, frames, close codes and UTF-8|

## HTTP/1.1

The whole-message API parses a complete request or response:

```lisp
(let ((request (cl-http1-codec:parse-http-request octets)))
  (cl-http1-codec:http-request-method request)  ; "GET"
  (cl-http1-codec:http-request-uri request)     ; "/index.html"
  (cl-http1-codec:http-message-headers request) ; (("host" . "example.com") ...)
  (cl-http1-codec:http-message-body request))   ; octet vector or NIL
```

Serialization works in the other direction:

```lisp
(cl-http1-codec:serialize-http-request
 (cl-http1-codec:%make-http-request
  :method "GET"
  :uri "/"
  :headers '(("host" . "example.com")
             ("connection" . "close"))))
```

For a server, use the incremental parser.  One parser belongs to one
connection; feed it whatever the socket returned:

```lisp
(let ((parser
        (cl-http1-codec:make-http1-parser
         :kind :request
         :on-request-line
         (lambda (method target major minor)
           (format t "~A ~A HTTP/~D.~D~%" method target major minor))
         :on-header
         (lambda (name value)
           (format t "~A: ~A~%" name value))
         :on-body
         (lambda (buffer start end)
           ;; BUFFER is reused after this callback returns; copy or send it now.
           (declare (ignore buffer start end)))
         :on-message-end
         (lambda (trailers)
           (declare (ignore trailers))
           (send-response socket))
         :on-error
         (lambda (condition)
           (format *error-output* "parse error: ~A~%" condition)))))
  (loop
    (multiple-value-bind (data count)
        (usocket:socket-receive socket buffer (length buffer)
                                :element-type '(unsigned-byte 8))
      (when (zerop count)
        (return))
      (cl-http1-codec:http1-parser-feed parser data :end count))))
```

`http1-parser-reset` starts a new message on a keep-alive connection.
`http1-parser-eof` tells the parser the peer closed, which finishes a
body-until-close response.

Complete runnable examples:

- `examples/http1-server.lisp` — usocket server using the streaming parser,
- `examples/http1-client.lisp` — usocket client using the whole-message API.

```sh
sbcl --script examples/http1-server.lisp
sbcl --script examples/http1-client.lisp
```

## HTTP/2

HTTP/2 is frame-oriented.  The codec parses and serializes individual frames
and keeps stream state; the connection, TLS and ALPN setup are yours.

```lisp
(let* ((settings (cl-http2-codec:make-settings-frame '((3 . 100))))
       (bytes    (cl-http2-codec:serialize-frame settings)))
  (multiple-value-bind (frame consumed)
      (cl-http2-codec:parse-frame bytes)
    (declare (ignore consumed))
    (cl-http2-codec:frame-type-name
     (cl-http2-codec:frame-header-type
      (cl-http2-codec:frame-header frame)))))
```

Header blocks use HPACK:

```lisp
(let* ((encoder (cl-http2-codec:make-hpack-encoder :huffman t))
       (block   (cl-http2-codec:hpack-encode
                 encoder '((":method" . "GET")
                           (":path" . "/")
                           (":scheme" . "https")))))
  (cl-http2-codec:hpack-decode
   (cl-http2-codec:make-hpack-decoder) block))
```

See `examples/http2-frames.lisp`.  A socket example would need TLS with ALPN
`h2`, so it is not part of this repository.

## HTTP/3

HTTP/3 runs over QUIC.  The codec provides QUIC variable-length integers,
HTTP/3 frames and QPACK field sections.

```lisp
(let* ((payload (map '(simple-array (unsigned-byte 8) (*))
                     #'char-code "hello"))
       (bytes   (cl-http3-codec:serialize-frame
                 (cl-http3-codec:make-data-frame payload))))
  (multiple-value-bind (frame consumed)
      (cl-http3-codec:parse-frame bytes)
    (declare (ignore consumed))
    (values (cl-http3-codec:frame-type frame)
            (cl-http3-codec:frame-payload frame))))
```

QPACK:

```lisp
(let* ((encoder (cl-http3-codec:make-qpack-encoder :huffman t))
       (block   (cl-http3-codec:qpack-encode
                 encoder '((":method" . "GET")
                           (":path" . "/")))))
  (cl-http3-codec:qpack-decode
   (cl-http3-codec:make-qpack-decoder) block))
```

QPACK encoder and decoder state is per connection and direction.  With a
positive `:max-table-capacity` the encoder inserts dynamic entries and uses
acknowledged ones; `qpack-encode` returns the field section and the encoder
stream octets:

```lisp
(multiple-value-bind (section encoder-stream)
    (cl-http3-codec:qpack-encode encoder fields :stream-id 4)
  ...)

(cl-http3-codec:qpack-decoder-receive decoder encoder-stream)
(multiple-value-bind (fields status)
    (cl-http3-codec:qpack-decode decoder section :stream-id 4)
  ...) ; status is NIL or :BLOCKED

(cl-http3-codec:qpack-encoder-receive
 encoder (cl-http3-codec:qpack-decoder-take-instructions decoder))
```

See `examples/http3-frames.lisp`.  A QUIC socket example belongs with a QUIC
transport, not with this codec.

## WebSocket

The codec computes the RFC 6455 handshake accept key and handles frames.  It
does not read the HTTP upgrade request or write the 101 response; use
`cl-http1-codec` for the request head.

```lisp
;; Server side: validate the client's key and build the response value.
(unless (cl-websocket-codec:valid-key-p key)
  (error "bad Sec-WebSocket-Key"))
(cl-websocket-codec:accept-key key)

;; Parse incoming frames.  A client must mask its frames.
(multiple-value-bind (frame next) (cl-websocket-codec:parse-frame buffer)
  (when frame
    (cl-websocket-codec:validate-frame frame :masked t)
    (list (cl-websocket-codec:ws-frame-opcode frame)
          (cl-websocket-codec:ws-frame-payload frame)
          next)))

;; Build an unmasked server text frame.
(cl-websocket-codec:make-frame 1 payload :fin t :mask nil)
```

See `examples/websocket-echo.lisp` for a usocket echo server with the
handshake and close handling.

## Tests

The test systems use FiveAM and need no network:

```sh
make test-http1
make test-http2
make test-http3
make test-websocket
make test            # all four
```

## Benchmark

The HTTP/1 benchmark compares the whole-message parser with the streaming
parser:

```sh
make bench-http1
```

It writes `benchmarks/results.tsv` by default; set `BENCH_HTTP1_OUT` to choose
another path.  `benchmarks/BASELINE.md` records the historical numbers and the
corpus.

## License

GPL-3.0-or-later.  See `LICENSE`.
