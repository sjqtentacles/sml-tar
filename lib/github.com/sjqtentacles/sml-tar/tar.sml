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
        (* find the earliest '/' whose tail (after it) is <= 100 bytes. A
           leading '/' cannot be the split point: an empty prefix means "no
           prefix", so the slash would be lost. *)
        fun find i =
          if i >= n then NONE
          else if String.sub (name, i) = #"/" andalso (n - i - 1) <= 100
          then SOME i
          else find (i + 1)
      in
        case find 1 of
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
      (* numeric octal field: (n-1) digits + trailing NUL within width n; a
         value needing all n digits fills the field without a terminator *)
      fun putOctal (off, value, width) =
        let val digits = if value < 0 then "" else octalStr (value, width - 1)
        in
          if value < 0 orelse String.size digits > width
          then raise Tar ("numeric field out of range: " ^ name)
          else putStr (off, digits, width)
        end

      fun hasNul s = Char.contains s #"\000"
      val link = linkName typ
      val size = Word8Vector.length data
      val dataless =
        case typ of
            Directory => true
          | Symlink _ => true
          | HardLink _ => true
          | _ => false
      val () = if name = "" then raise Tar "empty member name" else ()
      val () = if hasNul name orelse hasNul link
               then raise Tar "NUL byte in member name or link target" else ()
      val () = if String.size link > 100
               then raise Tar ("link target too long to encode: " ^ link) else ()
      val () = if dataless andalso size > 0
               then raise Tar ("directory or link with data: " ^ name) else ()

      val (prefix, nameField) = splitName name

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
      val () = putStr (157, link, 100)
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
    if start < 0 orelse len < 0 orelse len > Word8Vector.length v - start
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

  (* Parse a numeric field: NUL/space-padded octal, or the GNU base-256 form
     (top bit of the first byte set, then a big-endian two's-complement
     number). Returns the value and whether the field was well formed; for a
     malformed one the value is that of the digits before the bad byte.
     LargeInt because either form can exceed a 32-bit int. *)
  fun getNumber (v, off, width) : LargeInt.int * bool =
    let
      fun byte i = rd8 (v, off + i)
      fun isPad c = c = 32 orelse c = 0
      fun isOctal c = c >= 48 andalso c <= 55
      fun leading i =
        if i >= width then (0, true)
        else if isPad (byte i) then leading (i + 1)
        else digits (i, 0)
      and digits (i, acc) =
        if i < width andalso isOctal (byte i)
        then digits (i + 1, acc * 8 + Int.toLarge (byte i - 48))
        else (acc, trailing i)
      and trailing i = i >= width orelse (isPad (byte i) andalso trailing (i + 1))
      fun base256 (i, acc) =
        if i >= width then acc
        else base256 (i + 1, acc * 256 + Int.toLarge (byte i))
      val first = byte 0
    in
      if first < 128 then leading 0
      else
        (* seven value bits in the first byte, the highest being the sign *)
        (base256 (1, Int.toLarge (first - (if first >= 192 then 256 else 128))), true)
    end

  (* The payload size locates the next header, so it has to be exact. *)
  fun getSize (v, off, width) : int =
    let
      fun bad what = raise Tar (what ^ " size field at offset " ^ Int.toString off)
      val (n, wellFormed) = getNumber (v, off, width)
    in
      if not wellFormed then bad "unparsable"
      else if n < 0 then bad "negative"
      else Int.fromLarge n handle Overflow => bad "oversized"
    end

  (* Metadata does not affect where members lie, so a bad field does not make
     the archive unreadable: a value outside 0 .. hi reads as 0. The bounds are
     fixed so that every compiler gives the same answer, and are values that
     `write` accepts. *)
  fun getMeta hi (v, off, width) : int =
    let val (n, _) = getNumber (v, off, width)
    in if n >= 0 andalso n <= hi then Int.fromLarge n else 0 end

  (* is the 512-byte record at off all zero, i.e. the end-of-archive marker? *)
  fun isZeroRecord (v, off) =
    let fun loop i = i >= blockSize orelse (rd8 (v, off + i) = 0 andalso loop (i + 1))
    in loop 0 end

  (* The checksum is the sum of the header's bytes with the checksum field
     itself read as spaces. Some old writers summed signed chars, so either sum
     is accepted. Bytes after a NUL that ends the number are ignored, as other
     readers do. *)
  fun checkChecksum (v, off) =
    let
      fun sums (i, unsigned, signed) =
        if i >= blockSize then (unsigned, signed)
        else
          let val b = if i >= 148 andalso i < 156 then 32 else rd8 (v, off + i)
          in sums (i + 1, unsigned + b, signed + (if b >= 128 then b - 256 else b)) end
      val (unsigned, signed) = sums (0, 0, 0)
      fun matches width =
        let val (stored, wellFormed) = getNumber (v, off + 148, width)
        in
          wellFormed
          andalso (stored = Int.toLarge unsigned orelse stored = Int.toLarge signed)
        end
    in
      if matches 8 orelse matches (String.size (getStr (v, off + 148, 8)))
      then ()
      else raise Tar ("bad header checksum at offset " ^ Int.toString off)
    end

  (* POSIX magic only: old GNU headers have "ustar  " here and keep
     timestamps, not a path prefix, at offset 345 *)
  fun hasUstarMagic (v, off) =
    off + 262 < Word8Vector.length v
    andalso vecToStr (slice (v, off + 257, 6)) = "ustar\000"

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
      fun zeroToEnd i = i >= n orelse (rd8 (v, i) = 0 andalso zeroToEnd (i + 1))
      fun loop (off, acc) =
        if off + blockSize > n then
          if zeroToEnd off then List.rev acc
          else raise Tar ("truncated header at offset " ^ Int.toString off)
        else if isZeroRecord (v, off) then List.rev acc
        else
          let
            val () = checkChecksum (v, off)
            val name = parseName (v, off)
            val mode = getMeta 16777215 (v, off + 100, 8)
            val size = getSize (v, off + 124, 12)
            val mtime = getMeta 2147483647 (v, off + 136, 12)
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
