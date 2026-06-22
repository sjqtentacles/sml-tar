(* test_determinism.sml -- writing is deterministic: the same entries always
   produce byte-identical archives, with uid/gid/owner/group always zeroed. *)

structure DeterminismTests =
struct
  open Support

  fun run () =
    let
      val _ = Harness.section "deterministic re-write"
      val entries =
        [ T.file ("a.txt", vec "alpha"),
          T.file ("b/c.bin", vec (String.concat (List.tabulate (300, fn _ => "k")))),
          T.dir "b",
          { name = "n.txt", mode = oct "600", mtime = 1234567,
            data = vec "named", typ = T.Regular } ]
      val first  = T.write entries
      val second = T.write entries
      val () = checkBytes "two writes are byte-identical" (first, second)

      (* re-reading then re-writing reproduces the same bytes *)
      val again = T.write (T.read first)
      val () = checkBytes "read-then-write reproduces bytes" (first, again)

      val _ = Harness.section "uid/gid/owner are zeroed"
      val header = Word8VectorSlice.vector (Word8VectorSlice.slice (first, 0, SOME 512))
      (* uid field (108..115) and gid field (116..123): every byte is '0' or
         a NUL/space terminator -- never a non-zero octal digit *)
      fun fieldIsZeroed (lo, hi) =
        let fun loop i =
              i >= hi orelse
              (let val c = rd8 (header, i)
               in (c = 48 orelse c = 0 orelse c = 32) andalso loop (i + 1) end)
        in loop lo end
      val () = Harness.check "uid field zeroed" (fieldIsZeroed (108, 116))
      val () = Harness.check "gid field zeroed" (fieldIsZeroed (116, 124))
      (* uname (265..296) and gname (297..328) are empty (all NUL) *)
      fun fieldIsNul (lo, hi) =
        let fun loop i = i >= hi orelse (rd8 (header, i) = 0 andalso loop (i + 1))
        in loop lo end
      val () = Harness.check "uname field empty" (fieldIsNul (265, 297))
      val () = Harness.check "gname field empty" (fieldIsNul (297, 329))
    in
      ()
    end
end
