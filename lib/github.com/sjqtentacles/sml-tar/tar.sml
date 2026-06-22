(* tar.sml

   POSIX ustar archive reader/writer. A ustar archive is a sequence of
   512-byte records: per member, one header record followed by ceil(size/512)
   data records, terminated by (at least) two all-zero records.

   Numeric header fields are NUL-terminated ASCII octal; the header carries a
   simple additive checksum over its 512 bytes (with the checksum field itself
   read as 8 spaces). Writing is deterministic and zeroes uid/gid/owner/group
   so the output depends only on the supplied entries. *)

structure Tar :> TAR =
struct
  datatype typ =
      Regular
    | Directory
    | Symlink of string
    | HardLink of string
    | Other of char

  type entry =
    { name : string,
      mode : int,
      mtime : int,
      data : Word8Vector.vector,
      typ : typ }

  exception Tar of string

  val blockSize = 512

  (* --- byte <-> string helpers (byte-preserving) --- *)
  fun vecToStr v = Byte.bytesToString v
  fun strToVec s = Byte.stringToBytes s

  (* round n up to the next multiple of the block size *)
  fun roundUp n =
    if n mod blockSize = 0 then n else (n div blockSize + 1) * blockSize

  (* ===================== writing ===================== *)

  (* zero-padded octal string of exactly n digits *)
  fun octalStr (value, n) =
    StringCvt.padLeft #"0" n (Int.fmt StringCvt.OCT value)

  (* Split a path into (prefix, name) so that name <= 100 and prefix <= 155,
     using the ustar prefix field for long paths. Raises if impossible. *)
  fun splitName name =
    if String.size name <= 100 then ("", name)
    else
      let
        val n = String.size name
        (* find the earliest '/' whose tail (after it) is <= 100 bytes *)
        fun find i =
          if i >= n then NONE
          else if String.sub (name, i) = #"/" andalso (n - i - 1) <= 100
          then SOME i
          else find (i + 1)
      in
        case find 0 of
            SOME i =>
              let
                val prefix = String.substring (name, 0, i)
                val tail = String.substring (name, i + 1, n - i - 1)
              in
                if String.size prefix <= 155 then (prefix, tail)
                else raise Tar ("name too long to encode: " ^ name)
              end
          | NONE => raise Tar ("name too long to encode: " ^ name)
      end

  fun typeFlag Regular = #"0"
    | typeFlag Directory = #"5"
    | typeFlag (Symlink _) = #"2"
    | typeFlag (HardLink _) = #"1"
    | typeFlag (Other c) = c

  fun linkName (Symlink t) = t
    | linkName (HardLink t) = t
    | linkName _ = ""

  (* Build one 512-byte header for an entry. *)
  fun header { name, mode, mtime, data, typ } =
    let
      val arr = Word8Array.array (blockSize, 0w0)
      fun putStr (off, s, max) =
        let
          val k = Int.min (String.size s, max)
          fun loop i =
            if i >= k then ()
            else (Word8Array.update (arr, off + i,
                    Word8.fromInt (Char.ord (String.sub (s, i))));
                  loop (i + 1))
        in loop 0 end
      (* numeric octal field: (n-1) digits + trailing NUL within width n *)
      fun putOctal (off, value, width) =
        putStr (off, octalStr (value, width - 1), width)

      val (prefix, nameField) = splitName name
      val size = Word8Vector.length data

      val () = putStr (0, nameField, 100)
      val () = putOctal (100, mode, 8)
      val () = putOctal (108, 0, 8)            (* uid: deterministic zero *)
      val () = putOctal (116, 0, 8)            (* gid: deterministic zero *)
      val () = putOctal (124, size, 12)
      val () = putOctal (136, mtime, 12)
      (* checksum field (148..155) left as spaces while summing *)
      val () = let fun sp i = if i >= 156 then ()
                              else (Word8Array.update (arr, i, 0w32); sp (i + 1))
               in sp 148 end
      val () = Word8Array.update (arr, 156,
                 Word8.fromInt (Char.ord (typeFlag typ)))
      val () = putStr (157, linkName typ, 100)
      val () = putStr (257, "ustar", 5)        (* magic, NUL-terminated at 262 *)
      val () = putStr (263, "00", 2)           (* version *)
      (* uname/gname (265, 297) left empty; devmajor/devminor (329,337) zero;
         prefix at 345 *)
      val () = putStr (345, prefix, 155)

      (* additive checksum over all 512 bytes *)
      val sum =
        let fun loop (i, acc) =
              if i >= blockSize then acc
              else loop (i + 1, acc + Word8.toInt (Word8Array.sub (arr, i)))
        in loop (0, 0) end
      (* stored as 6 octal digits, NUL, space *)
      val () = putStr (148, octalStr (sum, 6), 6)
      val () = Word8Array.update (arr, 154, 0w0)
      val () = Word8Array.update (arr, 155, 0w32)
    in
      Word8Array.vector arr
    end

  val zeroBlock = Word8Vector.tabulate (blockSize, fn _ => 0w0)

  fun dataPadding data =
    let val size = Word8Vector.length data
        val pad = roundUp size - size
    in if pad = 0 then Word8Vector.fromList []
       else Word8Vector.tabulate (pad, fn _ => 0w0)
    end

  fun writeEntry (e : entry) =
    [ header e, #data e, dataPadding (#data e) ]

  fun write entries =
    Word8Vector.concat
      (List.concat (List.map writeEntry entries)
       @ [ zeroBlock, zeroBlock ])

  (* ===================== reading ===================== *)

  fun rd8 (v, i) =
    if i < 0 orelse i >= Word8Vector.length v
    then raise Tar "unexpected end of input"
    else Word8.toInt (Word8Vector.sub (v, i))

  fun slice (v, start, len) =
    if start < 0 orelse len < 0 orelse start + len > Word8Vector.length v
    then raise Tar "record extends past end of input"
    else Word8VectorSlice.vector (Word8VectorSlice.slice (v, start, SOME len))

  (* read a NUL-terminated (or fixed-width) string field *)
  fun getStr (v, off, max) =
    let
      fun len i =
        if i >= max then max
        else if rd8 (v, off + i) = 0 then i
        else len (i + 1)
    in
      vecToStr (slice (v, off, len 0))
    end

  (* parse a NUL/space-padded octal numeric field *)
  fun getOctal (v, off, width) =
    let
      fun loop (i, acc, started) =
        if i >= width then acc
        else
          let val c = rd8 (v, off + i) in
            if c >= 48 andalso c <= 55 then loop (i + 1, acc * 8 + (c - 48), true)
            else if not started andalso (c = 32 orelse c = 0)
            then loop (i + 1, acc, false)   (* leading padding *)
            else acc                         (* terminator *)
          end
    in loop (0, 0, false) end

  (* is the 512-byte record at off the end-of-archive marker? (NUL name) *)
  fun isZeroRecord (v, off) = rd8 (v, off) = 0

  fun hasUstarMagic (v, off) =
    off + 262 < Word8Vector.length v
    andalso getStr (v, off + 257, 5) = "ustar"

  fun parseTyp (v, off) =
    let
      val flag = rd8 (v, off + 156)
      fun link () = getStr (v, off + 157, 100)
    in
      case flag of
          0  => Regular
        | 48 => Regular        (* '0' *)
        | 53 => Directory      (* '5' *)
        | 50 => Symlink (link ())  (* '2' *)
        | 49 => HardLink (link ()) (* '1' *)
        | c  => Other (Char.chr c)
    end

  fun parseName (v, off) =
    let
      val nm = getStr (v, off, 100)
    in
      if hasUstarMagic (v, off) then
        let val prefix = getStr (v, off + 345, 155)
        in if prefix = "" then nm else prefix ^ "/" ^ nm end
      else nm
    end

  fun read v =
    let
      val n = Word8Vector.length v
      fun loop (off, acc) =
        if off + blockSize > n then List.rev acc
        else if isZeroRecord (v, off) then List.rev acc
        else
          let
            val name = parseName (v, off)
            val mode = getOctal (v, off + 100, 8)
            val size = getOctal (v, off + 124, 12)
            val mtime = getOctal (v, off + 136, 12)
            val typ = parseTyp (v, off)
            val dataStart = off + blockSize
            val data = slice (v, dataStart, size)
            val next = dataStart + roundUp size
          in
            loop (next, { name = name, mode = mode, mtime = mtime,
                          data = data, typ = typ } :: acc)
          end
    in
      loop (0, [])
    end

  (* ===================== convenience ===================== *)

  fun file (name, data) =
    { name = name, mode = 420 (* 0o644 *), mtime = 0, data = data, typ = Regular }

  fun dir name =
    { name = name, mode = 493 (* 0o755 *), mtime = 0,
      data = Word8Vector.fromList [], typ = Directory }
end
