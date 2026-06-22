(* demo.sml -- pack a couple of the repository's own files into a ustar
   archive, write it to bin/demo.tar, then read it back and verify every
   entry round-trips byte-exact. *)

fun readFile path =
  let val s = BinIO.openIn path
      val v = BinIO.inputAll s
  in BinIO.closeIn s; v end

fun writeFile (path, v) =
  let val s = BinIO.openOut path
  in BinIO.output (s, v); BinIO.closeOut s end

fun pad (s, n) =
  if String.size s >= n then s
  else s ^ String.implode (List.tabulate (n - String.size s, fn _ => #" "))

val () =
  let
    val names = [ "README.md", "Makefile", "sml.pkg" ]
    val entries = List.map (fn p => Tar.file (p, readFile p)) names

    val archiveBytes = Tar.write entries
    val () = writeFile ("bin/demo.tar", archiveBytes)

    val es = Tar.read archiveBytes
    val () = print "Packed bin/demo.tar:\n\n"
    val () = print (pad ("  name", 16) ^ pad ("size", 8) ^ "ok?\n")
    val ok = ref true
    val () =
      List.app
        (fn { name, data, ... } =>
           let
             val orig = readFile name
             val same = (data = orig)
             val () = if same then () else ok := false
           in
             print (pad ("  " ^ name, 16)
                    ^ pad (Int.toString (Word8Vector.length data), 8)
                    ^ (if same then "yes" else "NO") ^ "\n")
           end)
        es
    val () =
      print ("\narchive size: " ^ Int.toString (Word8Vector.length archiveBytes)
             ^ " bytes for " ^ Int.toString (List.length entries)
             ^ " files; all round-trip byte-exact: "
             ^ (if !ok then "yes" else "NO") ^ "\n")
  in
    if !ok then () else OS.Process.exit OS.Process.failure
  end
