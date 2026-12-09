SBCL            ?= sbcl
SBCL_FLAGS      ?= --dynamic-space-size 4096
QUICKLISP_SETUP ?= $(HOME)/quicklisp/setup.lisp

# Register this checkout so tests, examples and the benchmark find the codec
# systems without an installed copy.
LOCAL_PROJECTS = \
  --eval '(push \#p"$(CURDIR)/" ql:*local-project-directories*)' \
  --eval '(ql:register-local-projects)'

RUN = $(SBCL) $(SBCL_FLAGS) --non-interactive \
      --load $(QUICKLISP_SETUP) $(LOCAL_PROJECTS)

BENCH_HTTP1_OUT ?= benchmarks/results.tsv

.PHONY: test test-http1 test-http2 test-http3 test-websocket \
        bench-http1 run-http1-server run-http1-client run-websocket-echo \
        run-http2-frames run-http3-frames clean

test: test-http1 test-http2 test-http3 test-websocket

test-http1:
	$(RUN) --eval '(ql:quickload :cl-http1-codec-tests)' \
	  --eval '(asdf:test-system :cl-http1-codec-tests)' --quit

test-http2:
	$(RUN) --eval '(ql:quickload :cl-http2-codec-tests)' \
	  --eval '(asdf:test-system :cl-http2-codec-tests)' --quit

test-http3:
	$(RUN) --eval '(ql:quickload :cl-http3-codec-tests)' \
	  --eval '(asdf:test-system :cl-http3-codec-tests)' --quit

test-websocket:
	$(RUN) --eval '(ql:quickload :cl-websocket-codec-tests)' \
	  --eval '(asdf:test-system :cl-websocket-codec-tests)' --quit

bench-http1:
	CL_HTTP1_BENCH_OUT=$(BENCH_HTTP1_OUT) \
	  $(RUN) --load benchmarks/http1.lisp

run-http1-server:
	$(RUN) --load examples/http1-server.lisp

run-http1-client:
	$(RUN) --load examples/http1-client.lisp

run-websocket-echo:
	$(RUN) --load examples/websocket-echo.lisp

run-http2-frames:
	$(RUN) --load examples/http2-frames.lisp

run-http3-frames:
	$(RUN) --load examples/http3-frames.lisp

clean:
	find . -type f \( -name '*.fasl' -o -name 'results.tsv' \) -delete
