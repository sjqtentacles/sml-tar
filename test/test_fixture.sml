(* test_fixture.sml -- read a REAL .tar produced by the system tar command
   (`tar --format=ustar`, committed at test/fixtures/sample.tar) and assert the
   reader extracts the original file contents byte-exact. This proves interop
   with a real ustar writer.

   The fixture was created with:
     tar --format=ustar --uid 0 --gid 0 --uname '' --gname '' \
         -cf sample.tar hello.txt repeat.txt nested/deep.txt *)

structure FixtureTests =
struct
  open Support

  val path = "test/fixtures/sample.tar"

  (* canonical fixture content -- MUST stay byte-identical to the files that
     were packed into test/fixtures/sample.tar *)
  val helloText  = "Hello, tar from Standard ML!\n"
  val repeatLine = "The quick brown fox jumps over the lazy dog.\n"
  val repeatText = String.concat (List.tabulate (20, fn _ => repeatLine))
  val nestedText = "nested payload\n"

  fun run () =
    let
      val _ = Harness.section "read real .tar fixture (system `tar --format=ustar`)"
      val raw = readFileBytes path
      val es = T.read raw

      val () = Harness.checkInt "fixture entry count" (3, List.length es)
      val () = Harness.checkStringList "fixture names"
                 (["hello.txt", "repeat.txt", "nested/deep.txt"], List.map #name es)

      val hello = valOf (findEntry (es, "hello.txt"))
      val () = checkBytes "fixture hello.txt byte-exact" (vec helloText, #data hello)
      val () = checkTyp "fixture hello.txt regular" (T.Regular, #typ hello)
      val () = Harness.checkInt "fixture hello.txt mode" (oct "644", #mode hello)

      val repeat = valOf (findEntry (es, "repeat.txt"))
      val () = checkBytes "fixture repeat.txt byte-exact (900 bytes)" (vec repeatText, #data repeat)

      val deep = valOf (findEntry (es, "nested/deep.txt"))
      val () = checkBytes "fixture nested/deep.txt byte-exact" (vec nestedText, #data deep)

      val _ = Harness.section "re-pack fixture entries and re-read"
      (* take what we read from the real tar, write it back out with our own
         writer, and confirm it still round-trips byte-exact *)
      val rebuilt = T.write es
      val es2 = T.read rebuilt
      val () = checkBytes "re-packed hello.txt byte-exact"
                 (vec helloText, #data (valOf (findEntry (es2, "hello.txt"))))
      val () = checkBytes "re-packed repeat.txt byte-exact"
                 (vec repeatText, #data (valOf (findEntry (es2, "repeat.txt"))))
      val () = checkBytes "re-packed nested/deep.txt byte-exact"
                 (vec nestedText, #data (valOf (findEntry (es2, "nested/deep.txt"))))
    in
      ()
    end
end
