(* tar.sig

   Pure Standard ML reader/writer for POSIX ustar tar archives
   (IEEE Std 1003.1, the "ustar" interchange format).

   A tar archive is a flat sequence of members. Each member is a 512-byte
   header block followed by the member's data, padded up to the next 512-byte
   boundary. The archive ends with at least two consecutive all-zero blocks.

   Each header records the member name, a Unix mode, a modification time, a
   payload size, and a type (regular file, directory, symbolic / hard link).
   The header carries a simple additive checksum over its 512 bytes; this
   library both verifies the checksum on read and emits a correct one on write.

   Names longer than 100 bytes are handled via the ustar `prefix` field
   (split on a path separator); links carry their target in the `typ` value.

   Writing is deterministic: the same entries always produce the same bytes.
   The owner/group ids and names are always zeroed, and the modification time
   comes solely from the entry, so there is no dependence on a clock, the
   filesystem, or the environment. *)

signature TAR =
sig
  (* The kind of a member. `Symlink`/`HardLink` carry the link target name
     (the ustar `linkname` field); `Other` carries an unrecognised raw POSIX
     type flag byte so unusual archives still round-trip. *)
  datatype typ =
      Regular
    | Directory
    | Symlink of string
    | HardLink of string
    | Other of char

  (* A single archive member.

       name  : the path within the archive (e.g. "src/a.txt")
       mode  : the low 12 Unix permission bits (e.g. 0o644)
       mtime : modification time in seconds since the Unix epoch
       data  : the raw member payload (empty for directories / links)
       typ   : the member kind *)
  type entry =
    { name : string,
      mode : int,
      mtime : int,
      data : Word8Vector.vector,
      typ : typ }

  (* Raised on malformed input (truncated header or data, bad header checksum,
     unparsable size field), and by `write` for an entry it cannot encode. *)
  exception Tar of string

  (* Parse an archive from its raw bytes into the members it contains, in
     archive order. The two trailing zero blocks are consumed and not
     reported; an archive that ends without them is accepted. Raises `Tar` on
     malformed input, including any header whose checksum does not match.
     Headers without the ustar magic (v7, old GNU) are read too. Numeric fields may be octal or
     GNU base-256. An mtime outside 0 .. 2^31-1, or a mode of more than
     eight octal digits, reads as 0. *)
  val read : Word8Vector.vector -> entry list

  (* Serialize members to a ustar archive (header + padded data per member,
     then two zero blocks). Deterministic. Raises `Tar` for an entry the
     format cannot hold: a name that is empty or too long to encode even with
     the prefix field, a link target over 100 bytes, a NUL byte in either, a
     negative or oversized mode or mtime, or a directory or link with data. *)
  val write : entry list -> Word8Vector.vector

  (* --- convenience constructors --- *)

  (* A regular file with mode 0o644 and mtime 0. *)
  val file : string * Word8Vector.vector -> entry

  (* A directory with mode 0o755 and mtime 0. *)
  val dir : string -> entry
end
