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
    in
      ()
    end
end
