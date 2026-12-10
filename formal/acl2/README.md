# ACL2 pilot: QPACK codec models

This directory contains ACL2 books for pure QPACK layers.  It is a pilot for
using ACL2 on protocol code; it is not part of the ASDF or test build.

Use ACL2 8.5 with its system books installed.  Certify in this order:

```lisp
(certify-book "qpack-prefix")
(certify-book "qpack-string")
(certify-book "qpack-prefix-vectors")
(certify-book "qpack-huffman-table")
(certify-book "qpack-huffman")
(certify-book "qpack-huffman-vectors")
(certify-book "qpack-huffman-string")
(certify-book "qpack-huffman-string-vectors")
```

ACL2 8.5 with the system books (`acl2-books` on Debian) is needed for
`arithmetic-5/top` and `centaur/bitops/ihsext-basics`.  Generated `.cert`,
`.o` and `.port` files are ignored.

## Prefix integers

`qpack-prefix.lisp` proves:

- `qpack-dec-rest-enc-rest`: base-128 continuation octets round-trip;
- `qpack-dec-enc-correct`: the same result with an accumulator and bit shift;
- `qpack-dec-int-enc-int`: a prefix integer round-trips for arbitrary
  field-line flags in the high bits of the first octet;
- `qpack-dec-int-enc-int-append`: trailing bytes are left untouched;
- `qpack-enc-int-examples`: sample encodings match `cl-http3-codec`.

The first octet's low `P` bits are modeled with `loghead`, the same mask as
the implementation's `logand` with `low-mask`.

`qpack-prefix-vectors.lisp` is a generated differential check: 60 random
values, prefix widths, and flag bytes produced by `cl-http3-codec`.

## Identity strings

`qpack-string.lisp` models the H=0 string form: length prefix plus octets.  It
proves that a true list of octets round-trips and that trailing bytes stay in
the decoder result.

## Huffman

`qpack-huffman-table.lisp` is generated from the codec's RFC 7541 Appendix B
table.

`qpack-huffman.lisp` is an executable model of the Huffman payload: bit
packing with one padding and a prefix decoder.  It is checked against
`qpack-huffman-vectors.lisp`, generated from `cl-http3-codec`; the general
Huffman round-trip is not proved.

`qpack-huffman-string.lisp` models the H=1 string framing.  It is checked
against `qpack-huffman-string-vectors.lisp`.

Regenerate the differential books from the repository root:

```sh
sbcl --script formal/acl2/generate-vectors.lisp
sbcl --script formal/acl2/generate-huffman-vectors.lisp
sbcl --script formal/acl2/generate-huffman-string-vectors.lisp
```

Not modeled here:

- field-line dispatch,
- the QPACK dynamic table,
- the actual SBCL implementation.
