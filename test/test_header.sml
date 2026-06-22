(* test_header.sml -- ustar header structure & checksum correctness.

   These checks operate on the bytes produced by `Tar.write`, independently
   recomputing the additive header checksum and verifying the ustar magic,
   typeflag, and octal numeric fields land where POSIX says they should. *)

structure HeaderTests =
struct
  open Support

  fun run () =
    let
      val _ = Harness.section "ustar header: single regular file"
      val payload = vec "abc"
      val arc = T.write [ { name = "a.txt", mode = oct "644", mtime = 0,
                            data = payload, typ = T.Regular } ]
      val n = Word8Vector.length arc

      (* archive = 1 header + 1 data block + 2 zero blocks = 4 * 512 *)
      val () = Harness.checkInt "archive length is 4 blocks" (2048, n)

      (* extract the first 512-byte header block *)
      val header = Word8VectorSlice.vector (Word8VectorSlice.slice (arc, 0, SOME 512))

      (* name field starts at 0 *)
      val nameBytes = Word8VectorSlice.vector (Word8VectorSlice.slice (header, 0, SOME 5))
      val () = checkBytes "name field bytes" (vec "a.txt", nameBytes)

      (* magic "ustar\000" at offset 257 *)
      val magic = Word8VectorSlice.vector (Word8VectorSlice.slice (header, 257, SOME 6))
      val () = checkBytes "ustar magic at 257" (vec "ustar\000", magic)

      (* version "00" at offset 263 *)
      val version = Word8VectorSlice.vector (Word8VectorSlice.slice (header, 263, SOME 2))
      val () = checkBytes "ustar version 00 at 263" (vec "00", version)

      (* typeflag '0' (regular) at offset 156 *)
      val () = Harness.checkInt "typeflag '0' at 156" (48, rd8 (header, 156))

      (* the stored checksum equals the independently computed one *)
      val () = Harness.checkInt "header checksum matches recomputed"
                 (headerChecksum header, storedChecksum header)

      val _ = Harness.section "ustar header: directory typeflag"
      val arcD = T.write [ T.dir "d" ]
      val headerD = Word8VectorSlice.vector (Word8VectorSlice.slice (arcD, 0, SOME 512))
      val () = Harness.checkInt "directory typeflag '5' at 156" (53, rd8 (headerD, 156))
      val () = Harness.checkInt "directory header checksum matches recomputed"
                 (headerChecksum headerD, storedChecksum headerD)

      val _ = Harness.section "ustar header: 512-byte padding"
      (* a 600-byte payload spans two data blocks: header + 2 data + 2 zero *)
      val big = vec (String.concat (List.tabulate (600, fn _ => "x")))
      val arcBig = T.write [ T.file ("big", big) ]
      val () = Harness.checkInt "600-byte payload pads to 5 blocks"
                 (5 * 512, Word8Vector.length arcBig)
    in
      ()
    end
end
