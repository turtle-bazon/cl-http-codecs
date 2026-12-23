LISP            ?= sbcl
QUICKLISP_SETUP ?= $(HOME)/quicklisp/setup.lisp
# Use the shell so a Lisp path containing spaces is not split by make's notdir.
LISP_NAME       := $(shell basename "$(LISP)")

# Disable Quicklisp's local-projects searcher: tests resolve systems from the
# checkout and dists, and ECL on Windows returns NIL for file-write-date on a
# directory, which breaks the local-projects index freshness check.
QL_INIT = --load "$(QUICKLISP_SETUP)" --eval '(setf ql:*local-project-directories* nil)'

ifneq (,$(filter sbcl sbcl.exe,$(LISP_NAME)))
LISP_BATCH_FLAGS ?= --non-interactive
LISP_HEAP_FLAGS  ?= --dynamic-space-size 4096
else ifneq (,$(filter ecl ecl.exe,$(LISP_NAME)))
LISP_BATCH_FLAGS ?= --norc
LISP_HEAP_FLAGS  ?=
else ifneq (,$(filter ccl lx86cl lx86cl64 lx86cl64.exe lx86cl.exe wx86cl wx86cl64 wx86cl64.exe wx86cl.exe darm64cl,$(LISP_NAME)))
ifneq (,$(filter lx86cl lx86cl64 lx86cl64.exe lx86cl.exe wx86cl wx86cl64 wx86cl64.exe wx86cl.exe darm64cl,$(LISP_NAME)))
CCL_DEFAULT_DIRECTORY ?= $(dir $(abspath $(LISP)))
export CCL_DEFAULT_DIRECTORY
endif
LISP_BATCH_FLAGS ?= -n --batch
LISP_HEAP_FLAGS  ?=
else
LISP_BATCH_FLAGS ?= --non-interactive
LISP_HEAP_FLAGS  ?=
endif

LISP_FLAGS ?= $(LISP_HEAP_FLAGS)

# Discover systems from this checkout with ASDF's source registry rather than
# Quicklisp local projects, which would write a system-index.txt into the tree.
# CL_HTTP_CODECS_ROOT may be a Windows mixed path when native Windows Lisps
# run under MSYS2, where CURDIR would be an unusable POSIX path.
CL_HTTP_CODECS_ROOT ?= $(CURDIR)
ASDF_TREE = --eval '(asdf:initialize-source-registry (list :source-registry (list :tree "$(patsubst %/,%,$(CL_HTTP_CODECS_ROOT))/") :inherit-configuration))'

RUN = "$(LISP)" $(LISP_FLAGS) $(LISP_BATCH_FLAGS) \
      $(QL_INIT) $(ASDF_TREE)

BENCH_HTTP1_OUT ?= benchmarks/results.tsv

.PHONY: test test-http1 test-http2 test-http3 test-websocket \
        bench-http1 run-http1-server run-http1-client run-websocket-echo \
        run-http2-frames run-http3-frames clean

test: test-http1 test-http2 test-http3 test-websocket

test-http1:
	$(RUN) --eval '(ql:quickload :cl-http1-codec-tests)' \
	  --eval '(asdf:test-system :cl-http1-codec-tests)' --eval '(uiop:quit 0)'

test-http2:
	$(RUN) --eval '(ql:quickload :cl-http2-codec-tests)' \
	  --eval '(asdf:test-system :cl-http2-codec-tests)' --eval '(uiop:quit 0)'

test-http3:
	$(RUN) --eval '(ql:quickload :cl-http3-codec-tests)' \
	  --eval '(asdf:test-system :cl-http3-codec-tests)' --eval '(uiop:quit 0)'

test-websocket:
	$(RUN) --eval '(ql:quickload :cl-websocket-codec-tests)' \
	  --eval '(asdf:test-system :cl-websocket-codec-tests)' --eval '(uiop:quit 0)'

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
