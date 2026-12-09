# Benchmarks

`http1.lisp` compares the HTTP/1 whole-message parser with the incremental
streaming parser over a small corpus of requests and responses.  It is a plain
Lisp script, not an ASDF system.

Run it from the repository root:

```sh
make bench-http1
```

or directly:

```sh
sbcl --script benchmarks/http1.lisp
```

The default output is `benchmarks/results.tsv`.  Set `CL_HTTP1_BENCH_OUT` to
write somewhere else.  The file is not tracked.

`BASELINE.md` records the historical numbers and notes what the corpus and
the two implementations measure.
