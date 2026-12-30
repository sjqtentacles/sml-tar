(* test_roundtrip.sml -- write -> read round-trips over multiple files of
   varying sizes (including empty and non-block-multiple), directories, and
   links; plus end-of-archive zero-block handling. *)

structure RoundtripTests =
struct
  open Support

  val empty = vec ""
  val small = vec "x"
  val exact = vec (String.concat (List.tabulate (512, fn _ => "Z")))  (* exactly one block *)
  val odd   = vec (String.concat (List.tabulate (513, fn _ => "Q")))  (* one block + 1 *)
  val text  = vec "The quick brown fox.\n"

  fun run () =
    let
      val _ = Harness.section "round-trip: multiple files, varying sizes"
      val entries =
        [ T.file ("empty.txt", empty),
          T.file ("one.txt", small),
          T.file ("exact512.bin", exact),
          T.file ("odd513.bin", odd),
          T.file ("dir/text.txt", text) ]
      val arc = T.write entries
      val got = T.read arc

      val () = Harness.checkInt "entry count" (5, List.length got)
      val () = Harness.checkStringList "names preserved"
                 (["empty.txt", "one.txt", "exact512.bin", "odd513.bin", "dir/text.txt"],
                  List.map #name got)
      val () = checkBytes "empty payload" (empty, #data (valOf (findEntry (got, "empty.txt"))))
      val () = checkBytes "one-byte payload" (small, #data (valOf (findEntry (got, "one.txt"))))
      val () = checkBytes "exact-block payload" (exact, #data (valOf (findEntry (got, "exact512.bin"))))
      val () = checkBytes "block+1 payload" (odd, #data (valOf (findEntry (got, "odd513.bin"))))
      val () = checkBytes "text payload" (text, #data (valOf (findEntry (got, "dir/text.txt"))))

      val _ = Harness.section "round-trip: metadata preserved"
      val one = valOf (findEntry (got, "one.txt"))
      val () = Harness.checkInt "mode preserved" (oct "644", #mode one)
      val () = checkTyp "regular typ" (T.Regular, #typ one)

      val withMeta =
        T.read (T.write [ { name = "m", mode = oct "600", mtime = 1700000000,
                            data = vec "hi", typ = T.Regular } ])
      val m = hd withMeta
      val () = Harness.checkInt "custom mode" (oct "600", #mode m)
      val () = Harness.checkInt "mtime preserved" (1700000000, #mtime m)

      val _ = Harness.section "round-trip: directory and links"
      val mixed =
        [ T.dir "adir",
          T.file ("adir/f.txt", text),
          { name = "link", mode = oct "777", mtime = 0,
            data = empty, typ = T.Symlink "adir/f.txt" },
          { name = "hard", mode = oct "644", mtime = 0,
            data = empty, typ = T.HardLink "adir/f.txt" } ]
      val rmixed = T.read (T.write mixed)
      val () = Harness.checkInt "mixed entry count" (4, List.length rmixed)
      val () = checkTyp "directory typ" (T.Directory, #typ (valOf (findEntry (rmixed, "adir"))))
      val () = checkTyp "symlink typ + target"
                 (T.Symlink "adir/f.txt", #typ (valOf (findEntry (rmixed, "link"))))
      val () = checkTyp "hardlink typ + target"
                 (T.HardLink "adir/f.txt", #typ (valOf (findEntry (rmixed, "hard"))))

      val _ = Harness.section "round-trip: long name via ustar prefix"
      val longName =
        "a/very/deeply/nested/directory/structure/that/comfortably/exceeds/"
        ^ "one/hundred/bytes/in/its/total/encoded/path/length/and/then/some/"
        ^ "more/segments/file.txt"
      val () = Harness.check "long name exceeds 100 bytes" (String.size longName > 100)
      val rlong = T.read (T.write [ T.file (longName, vec "deep") ])
      val () = Harness.checkString "long name reconstructed"
                 (longName, #name (hd rlong))
      val () = checkBytes "long-name payload" (vec "deep", #data (hd rlong))

      val _ = Harness.section "end-of-archive: two trailing zero blocks"
      val arc1 = T.write [ T.file ("only", small) ]
      val ln = Word8Vector.length arc1
      val allZero =
        let fun loop i = i >= 1024 orelse (rd8 (arc1, ln - 1024 + i) = 0 andalso loop (i + 1))
        in loop 0 end
      val () = Harness.check "final 1024 bytes are zero" allZero

      (* trailing garbage after the two zero blocks must be ignored on read *)
      val withGarbage =
        Word8Vector.concat [ arc1, vec "junk-after-end-should-be-ignored" ]
      val () = Harness.checkInt "stops at zero blocks despite trailing bytes"
                 (1, List.length (T.read withGarbage))

      val _ = Harness.section "empty archive"
      val () = Harness.checkInt "no entries" (0, List.length (T.read (T.write [])))

      val _ = Harness.section "names: ustar prefix boundaries"
      fun rep (n, s) = String.concat (List.tabulate (n, fn _ => s))
      (* passes only for the documented exception *)
      fun checkTar name thunk =
        Harness.check name ((ignore (thunk ()); false) handle T.Tar _ => true | _ => false)
      fun names es = List.map #name (T.read (T.write es))
      fun checkName label nm =
        Harness.checkStringList label ([nm, "next"], names [T.file (nm, small), T.file ("next", small)])
      val () = checkName "100-byte name" (rep (100, "a"))
      val () = checkName "100-byte component with trailing slash" (rep (100, "a") ^ "/")
      val () = checkName "255 bytes: prefix 155, name 100" (rep (155, "p") ^ "/" ^ rep (99, "a"))
      val () = checkName "256 bytes: prefix 155, name 100" (rep (155, "p") ^ "/" ^ rep (100, "a"))
      val () = checkName "absolute name splits at a later slash"
                 ("/" ^ rep (50, "a") ^ "/" ^ rep (49, "b"))
      val () = checkTar "prefix of 156 bytes raises"
                 (fn () => T.write [T.file (rep (156, "p") ^ "/a" ^ rep (99, "a"), small)])
      val () = checkTar "absolute 101-byte name with one slash raises"
                 (fn () => T.write [T.file ("/" ^ rep (100, "a"), small)])
      val () = checkTar "empty name raises" (fn () => T.write [T.file ("", small)])
      val () = checkTar "NUL in a name raises" (fn () => T.write [T.file ("a\000b", small)])

      val _ = Harness.section "write refuses what the header cannot hold"
      fun member (mode, mtime, data, typ) =
        [ { name = "m", mode = mode, mtime = mtime, data = data, typ = typ } ]
      val () = checkTyp "100-byte link target"
                 (T.Symlink (rep (100, "t")),
                  #typ (hd (T.read (T.write (member (511, 0, empty, T.Symlink (rep (100, "t"))))))))
      val () = checkTar "101-byte symlink target raises"
                 (fn () => T.write (member (511, 0, empty, T.Symlink (rep (101, "t")))))
      val () = checkTar "101-byte hard link target raises"
                 (fn () => T.write (member (420, 0, empty, T.HardLink (rep (101, "t")))))
      val () = checkTar "NUL in a link target raises"
                 (fn () => T.write (member (511, 0, empty, T.Symlink "a\000b")))
      val () = checkTar "negative mtime raises"
                 (fn () => T.write (member (420, ~1, empty, T.Regular)))
      val () = checkTar "negative mode raises"
                 (fn () => T.write (member (~1, 0, empty, T.Regular)))
      val () = checkTar "mode of nine octal digits raises"
                 (fn () => T.write (member (oct "100000000", 0, empty, T.Regular)))
      val () = checkTar "directory with data raises"
                 (fn () => T.write (member (493, 0, small, T.Directory)))
      val () = checkTar "symlink with data raises"
                 (fn () => T.write (member (511, 0, small, T.Symlink "t")))
      val () = checkTar "hard link with data raises"
                 (fn () => T.write (member (420, 0, small, T.HardLink "t")))

      val _ = Harness.section "read: numeric fields and magic"
      (* overwrite part of a valid one-member archive's header, and make its
         checksum match again *)
      fun resum v = withChecksum (headerChecksum v) v
      fun patched (off, s) = resum (overwrite (arc1, off, s))
      fun mtimeOf field = #mtime (hd (T.read (patched (136, field))))
      val () = Harness.checkInt "mtime 2^31-1" (2147483647, mtimeOf "17777777777")
      (* an mtime never makes the archive unreadable, and reads the same on
         every compiler *)
      val () = Harness.checkInt "mtime 2^31 reads as 0" (0, mtimeOf "20000000000")
      fun repByte (n, c) = String.implode (List.tabulate (n, fn _ => c))
      val () = Harness.checkInt "base-256 mtime -1 reads as 0" (0, mtimeOf (repByte (12, #"\255")))
      val () = Harness.checkInt "base-256 mtime -2^31 reads as 0"
                 (0, mtimeOf (repByte (8, #"\255") ^ "\128\000\000\000"))
      val () = Harness.checkInt "base-256 mtime below -2^31 reads as 0"
                 (0, mtimeOf (repByte (8, #"\255") ^ "\127\255\255\255"))
      val () = Harness.checkIntList "mtime -1: read, write, read"
                 ([0], List.map #mtime (T.read (T.write (T.read (patched (136, repByte (12, #"\255")))))))
      val () = Harness.checkIntList "oversized base-256 mode: read, write, read"
                 ([0], List.map #mode (T.read (T.write (T.read
                         (patched (100, "\128\000\000\000\001\000\000\000"))))))
      val () = Harness.checkInt "base-256 mtime 2^31-1"
                 (2147483647, mtimeOf ("\128" ^ repByte (7, #"\000") ^ "\127\255\255\255"))
      val () = Harness.checkInt "base-256 mtime 2^34 reads as 0"
                 (0, mtimeOf ("\128" ^ repByte (6, #"\000") ^ "\004\000\000\000\000"))
      val () = Harness.checkInt "mtime digits after the terminator are ignored"
                 (1, mtimeOf "000001 00001")
      val () = Harness.checkInt "base-256 mode" (420, #mode (hd (T.read (patched (100, "\128\000\000\000\000\000\001\164")))))
      val () = Harness.checkInt "negative base-256 mode reads as 0"
                 (0, #mode (hd (T.read (patched (100, repByte (8, #"\255"))))))
      val () = Harness.checkInt "space padding" (83, mtimeOf "      123 \000 ")
      val () = Harness.checkInt "blank field is zero" (0, mtimeOf "            ")
      val () = checkTar "huge size raises" (fn () => T.read (patched (124, "17777777777")))
      val () = checkTar "non-octal digit raises" (fn () => T.read (patched (124, "00000000019")))
      val () = checkTar "size digits after the terminator raise"
                 (fn () => T.read (patched (124, "000001 00001")))
      val () = checkBytes "base-256 size"
                 (small, #data (hd (T.read (patched (124, "\128" ^ repByte (10, #"\000") ^ "\001")))))
      val () = checkTar "negative base-256 size raises"
                 (fn () => T.read (patched (124, repByte (12, #"\255"))))
      val () = checkTar "huge base-256 size raises"
                 (fn () => T.read (patched (124, "\128" ^ repByte (11, #"\255"))))
      val gnu = resum (overwrite (patched (257, "ustar  \000"), 345, "12345670000"))
      val () = Harness.checkStringList "old GNU header has no path prefix"
                 (["only"], List.map #name (T.read gnu))

      val _ = Harness.section "read: header checksum"
      fun tarMessage thunk =
        (ignore (thunk ()); "returned") handle T.Tar m => m | _ => "other exception"
      fun badSum name (off, v) =
        Harness.checkString name
          ("bad header checksum at offset " ^ Int.toString off, tarMessage (fn () => T.read v))
      val () = badSum "damaged name" (0, overwrite (arc1, 0, "O"))
      val () = badSum "damaged last header byte" (0, overwrite (arc1, 511, "x"))
      val () = badSum "damaged mtime" (0, overwrite (arc1, 136, "1"))
      val () = badSum "checksum one too low" (0, withChecksum (headerChecksum arc1 - 1) arc1)
      val () = badSum "checksum one too high" (0, withChecksum (headerChecksum arc1 + 1) arc1)
      val () = badSum "blank checksum" (0, overwrite (arc1, 148, "        "))
      val () = badSum "junk in the checksum field" (0, overwrite (arc1, 154, "x"))
      val () = badSum "512 bytes of A" (0, vec (rep (512, "A")))
      val () = badSum "damaged second member"
                 (1024, overwrite (T.write [T.file ("a", small), T.file ("b", small)], 1024, "c"))
      val () = Harness.checkInt "checksum padded with spaces" (1,
                 List.length (T.read (overwrite (arc1, 148,
                   StringCvt.padLeft #" " 6 (Int.fmt StringCvt.OCT (headerChecksum arc1))))))
      val () = Harness.checkInt "junk after the checksum's NUL" (1,
                 List.length (T.read (overwrite (arc1, 155, "x"))))
      val () = badSum "wrong checksum with junk after its NUL"
                 (0, overwrite (withChecksum (headerChecksum arc1 + 1) arc1, 155, "x"))
      (* two bytes over 127 in the name: a sum of signed chars is 512 lower *)
      val high = T.write [T.file ("\195\169", small)]
      fun highName v = List.map #name (T.read v)
      val () = Harness.checkStringList "unsigned sum of high bytes" (["\195\169"], highName high)
      val () = Harness.checkStringList "signed sum of high bytes" (["\195\169"],
                 highName (withChecksum (headerChecksum high - 512) high))
      val () = badSum "neither sum" (0, withChecksum (headerChecksum high - 256) high)

      val _ = Harness.section "read: truncated input"
      fun firstBytes n = Word8VectorSlice.vector (Word8VectorSlice.slice (arc1, 0, SOME n))
      fun count v = List.length (T.read v)
      val () = Harness.checkInt "no bytes" (0, count empty)
      val () = Harness.checkInt "no end marker" (1, count (firstBytes 1024))
      val () = Harness.checkInt "end marker cut short" (1, count (firstBytes 1100))
      val () = Harness.checkInt "one zero block" (1, count (firstBytes 1536))
      val () = checkTar "100-byte input raises" (fn () => T.read (vec (rep (100, "A"))))
      val () = checkTar "511 bytes of a header raise" (fn () => T.read (firstBytes 511))
      val () = checkTar "missing data raises" (fn () => T.read (firstBytes 512))
      val () = Harness.checkString "partial second header"
                 ("truncated header at offset 1024",
                  tarMessage (fn () => T.read (Word8Vector.concat [firstBytes 1024, vec "junk"])))
    in
      ()
    end
end
