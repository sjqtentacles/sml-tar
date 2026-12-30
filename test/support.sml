(* support.sml -- shared helpers for the sml-tar test suites. *)

structure Support =
struct
  structure T = Tar

  (* Standard ML has no octal integer literals; this parses an octal digit
     string into an int so Unix file modes read naturally in the tests. *)
  fun oct s =
    List.foldl (fn (c, acc) => acc * 8 + (Char.ord c - 48)) 0 (String.explode s)

  (* string <-> raw byte vector (byte-preserving) *)
  fun vec s = Byte.stringToBytes s
  fun str v = Byte.bytesToString v

  (* raw bytes -> lowercase hex, for failure messages / structure checks *)
  fun toHex v =
    String.concat
      (List.map
         (fn w =>
            let val n = Word8.toInt w
                fun d k = String.sub ("0123456789abcdef", k)
            in String.implode [d (n div 16), d (n mod 16)] end)
         (Word8Vector.foldr (op ::) [] v))

  (* compare two byte vectors, reporting hex on mismatch *)
  fun checkBytes name (expected, actual) =
    Harness.checkString name (toHex expected, toHex actual)

  (* read a single byte of a Word8Vector as an int *)
  fun rd8 (v, i) = Word8.toInt (Word8Vector.sub (v, i))

  (* read a whole file as raw bytes *)
  fun readFileBytes path =
    let
      val s = BinIO.openIn path
      val v = BinIO.inputAll s
    in
      BinIO.closeIn s; v
    end

  (* render a member type for failure messages *)
  fun typToString T.Regular = "Regular"
    | typToString T.Directory = "Directory"
    | typToString (T.Symlink t) = "Symlink(" ^ t ^ ")"
    | typToString (T.HardLink t) = "HardLink(" ^ t ^ ")"
    | typToString (T.Other c) = "Other(" ^ Char.toString c ^ ")"
  fun checkTyp name (expected, actual) =
    Harness.checkString name (typToString expected, typToString actual)

  (* find an entry by name in a list *)
  fun findEntry (es, name) =
    List.find (fn (e : T.entry) => #name e = name) es

  (* the additive ustar header checksum over a 512-byte block, computed with
     the 8 checksum bytes (148..155) treated as ASCII spaces. Independent of
     the implementation so the test can cross-check. *)
  fun headerChecksum block =
    let
      fun byte i =
        if i >= 148 andalso i < 156 then 32 else rd8 (block, i)
      fun loop (i, acc) =
        if i >= 512 then acc else loop (i + 1, acc + byte i)
    in
      loop (0, 0)
    end

  (* an archive with its first header's checksum field set to `sum` *)
  fun withChecksum sum v =
    let val field = StringCvt.padLeft #"0" 6 (Int.fmt StringCvt.OCT sum) ^ "\000 "
    in
      Word8Vector.mapi
        (fn (i, b) => if i >= 148 andalso i < 156
                      then Byte.charToByte (String.sub (field, i - 148)) else b) v
    end

  (* overwrite bytes of an archive from `off` on *)
  fun overwrite (v, off, s) =
    Word8Vector.mapi
      (fn (i, b) => if i >= off andalso i < off + String.size s
                    then Byte.charToByte (String.sub (s, i - off)) else b) v

  (* the stored checksum from a header block (octal field at 148..155) *)
  fun storedChecksum block =
    let
      fun loop (i, acc) =
        if i >= 156 then acc
        else
          let val c = rd8 (block, i)
          in
            if c >= 48 andalso c <= 55 then loop (i + 1, acc * 8 + (c - 48))
            else if c = 32 orelse c = 0 then
              (* skip leading/trailing padding but stop after digits seen *)
              (if acc = 0 then loop (i + 1, acc) else acc)
            else acc
          end
    in
      loop (148, 0)
    end
end
