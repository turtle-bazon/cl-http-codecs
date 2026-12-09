> Historical: these numbers were recorded while fast-http was still the
> server parser.  fast-http has since been removed from the server and the
> benchmark now compares the whole-message codec with the streaming codec.

# HTTP/1 parser baseline and streaming replacement

Date: 2026-12-08  
SBCL: 2.6.7  
CPU: Intel Xeon (Skylake), 4 vCPU  
Kernel: Linux 6.1 x86_64  
Command: `make bench-http1`  
Iterations: 100,000 per parser/corpus, best of 3

## Before the streaming parser

| corpus | parser | requests/s | MB/s | bytes/request |
|---|---|---:|---:|---:|
| get | fast-http | 213,663 | 15.1 | 1,151 |
| get | cl-http1-codec | 92,932 | 6.6 | 1,312 |
| post | fast-http | 210,072 | 46.7 | 1,263 |
| post | cl-http1-codec | 80,640 | 17.9 | 1,776 |
| chunked | fast-http | 263,143 | 57.7 | 975 |
| chunked | cl-http1-codec | 61,121 | 13.4 | 1,920 |
| many-headers | fast-http | 40,062 | 21.1 | 8,766 |
| many-headers | cl-http1-codec | 15,605 | 8.2 | 9,039 |
| response | fast-http | 263,143 | 84.3 | 1,024 |
| response | cl-http1-codec | 98,809 | 31.7 | 1,535 |

The whole-message codec was roughly **0.23x–0.44x** fast-http's rate.

## With the streaming parser

| corpus | parser | requests/s | MB/s | bytes/request |
|---|---|---:|---:|---:|
| get | fast-http | 260,402 | 18.4 | 1,151 |
| get | cl-http1-codec stream | 431,010 | 30.4 | 464 |
| post | fast-http | 229,344 | 51.0 | 1,263 |
| post | cl-http1-codec stream | 271,724 | 60.4 | 592 |
| chunked | fast-http | 238,082 | 52.2 | 976 |
| chunked | cl-http1-codec stream | 257,718 | 56.5 | 496 |
| many-headers | fast-http | 40,320 | 21.2 | 8,766 |
| many-headers | cl-http1-codec stream | 58,408 | 30.7 | 3,664 |
| response | fast-http | 257,717 | 82.6 | 1,024 |
| response | cl-http1-codec stream | 357,122 | 114.4 | 416 |

The streaming parser is at or above fast-http on all five corpora in this
run.  Absolute rates vary between runs because the benchmark host is a shared
4-vCPU VM; the gap on the narrow corpora is several tens of percent, and the
many-header corpus is the most allocation-sensitive.  The streaming parser
allocates substantially less per message because it passes body slices
directly from its buffer instead of building a body vector, and it parses
header and request lines byte-wise without intermediate `subseq`/`string-trim`
strings.

## What is measured

- fast-http: its incremental parser callback path, one message per feed, no
  body storage.
- cl-http1-codec (whole): `parse-http-request` / `parse-http-response`, which
  allocate a request/response struct, header alist and body vector per message.
- cl-http1-codec stream: `make-http1-parser` + `http1-parser-feed`, one parser
  reused across messages, body callbacks only (no header consumer callbacks).
- Correctness is checked before timing: all three must produce the same body
  bytes for every corpus entry, and fast-http and both codecs must agree on
  the request line.

The benchmark does not install header callbacks on either parser.  In the
server path both parsers must hand header names and values to the application;
the streaming parser already materialises those strings internally, so adding
the callback is close to free, while fast-http would have to allocate them in
the callback.  The numbers above are therefore a parser-core comparison, not a
full request-envelope comparison.

## Correctness

`cl-http1-codec-tests` covers the streaming parser separately:

- one byte at a time, including every split point of a request,
- Content-Length and chunked bodies, chunk extensions and trailers,
- pipelined messages,
- `Expect: 100-continue`,
- HEAD, 204 and 304 responses, and responses delimited by close,
- conflicting or duplicate `Content-Length`,
- duplicate `Transfer-Encoding`, unsupported codings and TE+CL,
- obs-fold, invalid header names and chunk sizes,
- body and header limits,
- reset and partial-message EOF.

The whole-message API is unchanged; the streaming API is additive.
