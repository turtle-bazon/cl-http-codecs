# ACL2 pilot: QPACK prefix integers

This directory contains an ACL2 book for QPACK prefix integers.  It is a
pilot for using ACL2 on pure protocol code; it is not part of the ASDF or
test build.

Use ACL2 8.5 with its system books installed:

```sh
cd formal/acl2
acl2
ACL2 !> (certify-book "qpack-prefix")
ACL2 !> (certify-book "qpack-string")
ACL2 !> (certify-book "qpack-prefix-vectors")
ACL2 !> (include-book "qpack-prefix")
ACL2 !> :q
```

ACL2 8.5 with the system books (`acl2-books` on Debian) is needed for
`arithmetic-5/top` and `centaur/bitops/ihsext-basics`.  The generated
`.cert`, `.o` and `.port` files are ignored.

The book proves:

- `qpack-dec-rest-enc-rest`: base-128 continuation octets round-trip;
- `qpack-dec-enc-correct`: the same result stated with an accumulator and bit
  shift;
- `qpack-dec-int-enc-int`: a prefix integer round-trips for arbitrary
  field-line flags in the high bits of the first octet;
- `qpack-enc-int-examples`: sample encodings match `cl-http3-codec`.

The first octet's low `P` bits are modeled with `loghead`, which is the same
masking operation as the implementation's `logand` with `low-mask`.

`qpack-string.lisp` models the identity (H=0) string form: a length prefix,
then that many octets.  It proves that a true list of octets round-trips and
that the decoder leaves trailing bytes untouched.

`qpack-prefix-vectors.lisp` is a generated differential check: 60 random
values, prefix widths, and flag bytes produced by `cl-http3-codec`.  Regenerate
it from the repository root with:

```sh
sbcl --script formal/acl2/generate-vectors.lisp
```

Not modeled here:

- Huffman strings,
- field-line dispatch,
- the QPACK dynamic table,
- the actual SBCL implementation.

The next useful step is differential execution against
`cl-http3-codec`, or a separate model for the Huffman/string layer.
