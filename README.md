# sml-zip

[![CI](https://github.com/sjqtentacles/sml-zip/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-zip/actions/workflows/ci.yml)

Pure Standard ML reader/writer for **PK ZIP archives** (PKWARE APPNOTE) — local
file headers, a central directory, and an end-of-central-directory record, with
**store** (method 0) and **deflate** (method 8) compression and **CRC-32**
integrity. No FFI, no C, no external tools: it runs identically under
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

This is distinct from `sml-gzip` / `sml-deflate`'s zlib/gzip stream wrappers:
those produce single-member RFC 1950 / RFC 1952 streams, whereas `sml-zip`
builds the multi-file PK container that tools like `zip`/`unzip`, Finder, and
Explorer read and write.

```sml
(* pack two files: one stored, one deflated *)
val bytes =
  Zip.write
    { level = 9,
      entries =
        [ Zip.stored   ("notes.txt", Byte.stringToBytes "hello\n"),
          Zip.deflated ("data.csv",  Byte.stringToBytes bigCsv) ] }

(* read it back; each entry's CRC-32 is verified on read *)
val arc   = Zip.read bytes
val names = Zip.names arc                         (* ["notes.txt","data.csv"] *)
val csv   = #contents (valOf (Zip.find arc "data.csv"))
```

## Features

- **Read** any ZIP produced by `zip`, `7z`, libarchive, etc.: scans the
  end-of-central-directory record, walks the central directory, follows each
  local file header, inflates deflated entries, and **verifies CRC-32**.
- **Write** deterministic archives (every entry is dated 1980-01-01 00:00:00, so
  the same inputs always yield byte-identical output) with per-entry `Stored` /
  `Deflated` method selection. Names holding UTF-8 are flagged as such.
- **Pure & portable**: byte-identical results on MLton and Poly/ML.
- Vendors [`sml-deflate`](https://github.com/sjqtentacles/sml-deflate)
  (RFC 1951 inflate/deflate) and
  [`sml-codec`](https://github.com/sjqtentacles/sml-codec) (CRC-32),
  byte-for-byte.

## API

```sml
datatype method = Stored | Deflated
type entry   = { name : string, contents : Word8Vector.vector, method : method }
type archive
exception Zip of string

val read    : Word8Vector.vector -> archive
val entries : archive -> entry list
val names   : archive -> string list
val find    : archive -> string -> entry option

val write   : { entries : entry list, level : int } -> Word8Vector.vector

val stored   : string * Word8Vector.vector -> entry
val deflated : string * Word8Vector.vector -> entry
val archive  : entry list -> archive
val toBytes  : { archive : archive, level : int } -> Word8Vector.vector
```

`read` raises `Zip` on a malformed archive (bad signature, truncated record,
failed inflate, CRC-32 mismatch, or unsupported compression method). `level`
is the DEFLATE level (0..9) applied to `Deflated` entries; `Stored` entries
ignore it. `write` raises `Zip` for what the format cannot represent without
ZIP64: more than 65535 entries, a name over 65535 bytes, or a size or offset of
4 GiB.

## Build & test

```sh
make test        # MLton: build + run the suite
make test-poly   # Poly/ML: run the suite
make all-tests   # both compilers
make example     # pack a few of this repo's files into bin/demo.zip and read back
```

Both compilers report `102 passed, 0 failed`. The suite covers write→read
round-trips (store + deflate, mixed, empty), CRC-32 placement in the local and
central headers (plus a tamper-detection check), local-file-header /
central-directory / end-of-central-directory structure assertions, write
determinism, format limits, out-of-range header fields, and **reading a real
`.zip` fixture produced by the system `zip` command**
(`test/fixtures/sample.zip`) with byte-exact extraction.

## Example

`make example` packs some of this repository's own files into `bin/demo.zip`
(mixing stored and deflated entries), then reads the archive back and confirms
every entry round-trips byte-exact:

```
Packed bin/demo.zip:

  name            method    orig    ok?
  README.md       deflate   4659    yes
  src/zip.sig     deflate   2972    yes
  Makefile        stored    1887    yes
  sml.pkg         stored    127     yes

archive size: 5861 bytes for 4 files; all round-trip byte-exact: yes
```

The resulting `bin/demo.zip` opens in any standard ZIP tool (`unzip -t` passes).

## Layout

Layout B (vendored dependencies): own sources in `src/`; dependency trees under
`lib/github.com/sjqtentacles/` (`sml-deflate`, which itself vendors `sml-codec`
for CRC-32), loaded in dependency order. The vendored trees are byte-identical
to their upstreams (`diff -rq`).

## License

MIT — see [LICENSE](LICENSE).
