# sml-tar

[![CI](https://github.com/sjqtentacles/sml-tar/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-tar/actions/workflows/ci.yml)

POSIX **ustar** tar archive read/write in pure Standard ML.

`tar` is the classic Unix archive format: a flat sequence of members, each a
512-byte header block followed by the member's data padded to the next 512-byte
boundary, with the stream terminated by two all-zero blocks. This library reads
and writes the **ustar** interchange format (IEEE Std 1003.1) — regular files,
directories, and symbolic / hard links — with the additive header checksum
verified on read and emitted on write. It is a single, self-contained `Tar`
structure over the Basis library, with no dependencies, no FFI, no threads, and
no clock.

Writing is **deterministic**: the same entries always produce byte-for-byte
identical output. The owner/group ids and names are always zeroed and the
modification time comes solely from the entry, so there is no dependence on the
filesystem, the environment, or wall-clock time. Pairs naturally with
[`sml-gzip`](https://github.com/sjqtentacles/sml-gzip) for `.tar.gz` (kept
standalone — gzip is not vendored here).

Verified on **MLton** and **Poly/ML** against a real `.tar` produced by the
system `tar --format=ustar`; the suite produces identical results on both.

## API

```sml
structure Tar : sig
  datatype typ =
      Regular
    | Directory
    | Symlink of string      (* link target *)
    | HardLink of string     (* link target *)
    | Other of char          (* raw POSIX type flag *)

  type entry =
    { name : string,                  (* in-archive path, e.g. "src/a.txt" *)
      mode : int,                      (* low 12 Unix permission bits *)
      mtime : int,                     (* seconds since the Unix epoch *)
      data : Word8Vector.vector,       (* raw payload *)
      typ : typ }

  exception Tar of string

  val read  : Word8Vector.vector -> entry list
  val write : entry list -> Word8Vector.vector

  (* convenience constructors *)
  val file : string * Word8Vector.vector -> entry   (* mode 0644, mtime 0 *)
  val dir  : string -> entry                         (* mode 0755, mtime 0 *)
end
```

`read` parses an archive into its members (in archive order); the two trailing
zero blocks and any bytes after them are ignored. `write` serializes members
into a ustar archive. Bytes are `Word8Vector.vector` throughout. Names longer
than 100 bytes are encoded via the ustar `prefix` field (split on a `/`).
`write` raises `Tar` for an entry the format cannot hold, such as a link target
over 100 bytes; `read` raises it for a header whose checksum does not match, a
malformed size field, or a truncated header or payload. GNU base-256 numbers are understood; an mtime outside 0 .. 2^31-1 reads as 0.

### Example

```sml
val tarball =
  Tar.write
    [ Tar.file ("hello.txt", Byte.stringToBytes "Hello, tar!\n"),
      Tar.dir  "logs",
      Tar.file ("logs/app.log", Byte.stringToBytes "started\n") ]

val members = Tar.read tarball
(* members = [ {name="hello.txt", ...}, {name="logs", ...},
               {name="logs/app.log", ...} ] *)
```

See [`examples/demo.sml`](examples/demo.sml); run it with `make example`. It
packs a few of this repository's own files into `bin/demo.tar` and reads them
back, verifying each is byte-exact:

```
Packed bin/demo.tar:

  name          size    ok?
  README.md     ...     yes
  Makefile      ...     yes
  sml.pkg       ...     yes

archive size: ... bytes for 3 files; all round-trip byte-exact: yes
```

The written archive is a standard ustar stream and extracts with the system
`tar` (`tar -xf bin/demo.tar`).

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-tar
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-tar/tar.mlb` from your own `.mlb`
(MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                      smlpkg manifest
Makefile                                     MLton + Poly/ML targets
.github/workflows/ci.yml                     CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-tar/
  tar.sig        TAR signature
  tar.sml        ustar reader/writer
  sources.mlb    ordered source list
  tar.mlb        public basis
examples/
  demo.sml       packs repo files, reads them back
test/
  harness.sml         shared assertion harness
  support.sml         byte/hex/checksum helpers
  test_header.sml     ustar header structure + checksum
  test_roundtrip.sml  write->read over varied sizes, links, prefix names
  test_fixture.sml    reads a real system-tar .tar fixture byte-exact
  test_determinism.sml deterministic output; zeroed uid/gid/owner
  fixtures/sample.tar real `tar --format=ustar` archive
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

107 deterministic checks across four suites:

- **ustar header** — independently recomputes the additive header checksum and
  verifies the `ustar` magic, version, typeflag, and 512-byte block padding.
- **round-trip** — `write` → `read` over empty / one-byte / exact-block /
  block-plus-one / multi-file payloads, directories, symbolic and hard links,
  long names via the `prefix` field, and end-of-archive zero-block handling
  (including ignoring trailing garbage); entries `write` must refuse; and
  malformed and base-256 numeric fields, damaged headers and truncated input on
  `read`.
- **real fixture** — reads [`test/fixtures/sample.tar`](test/fixtures/sample.tar),
  created with the system `tar --format=ustar`, and asserts the reader extracts
  every member byte-exact, then re-packs and re-reads them.
- **determinism** — two writes are byte-identical; read-then-write reproduces
  the bytes; uid/gid/uname/gname are zeroed.

Run `make all-tests` to verify identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
