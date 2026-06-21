(* demo.sml -- pack a few of the repository's own files into a .zip archive
   (mixing stored + deflated), write it to bin/demo.zip, then read it back and
   verify every entry round-trips byte-exact. *)

fun readFile path =
  let val s = BinIO.openIn path
      val v = BinIO.inputAll s
  in BinIO.closeIn s; v end

fun writeFile (path, v) =
  let val s = BinIO.openOut path
  in BinIO.output (s, v); BinIO.closeOut s end

fun pad (s, n) = if String.size s >= n then s else s ^ String.implode (List.tabulate (n - String.size s, fn _ => #" "))

val () =
  let
    (* Source files to pack; small text -> stored, larger -> deflated. *)
    val plan =
      [ ("README.md",   Zip.Deflated),
        ("src/zip.sig", Zip.Deflated),
        ("Makefile",    Zip.Stored),
        ("sml.pkg",     Zip.Stored) ]

    val entries =
      List.map
        (fn (path, method) =>
           { name = path, contents = readFile path, method = method })
        plan

    val archiveBytes = Zip.write { entries = entries, level = 9 }
    val () = writeFile ("bin/demo.zip", archiveBytes)

    (* Read it back and verify. *)
    val arc = Zip.read archiveBytes
    val () = print "Packed bin/demo.zip:\n\n"
    val () = print (pad ("  name", 18) ^ pad ("method", 10)
                    ^ pad ("orig", 8) ^ "ok?\n")
    val ok = ref true
    val () =
      List.app
        (fn { name, contents, method } =>
           let
             val orig = readFile name
             val same = (contents = orig)
             val () = if same then () else ok := false
             val m = case method of Zip.Stored => "stored" | Zip.Deflated => "deflate"
           in
             print (pad ("  " ^ name, 18) ^ pad (m, 10)
                    ^ pad (Int.toString (Word8Vector.length orig), 8)
                    ^ (if same then "yes" else "NO") ^ "\n")
           end)
        (Zip.entries arc)
    val () =
      print ("\narchive size: " ^ Int.toString (Word8Vector.length archiveBytes)
             ^ " bytes for " ^ Int.toString (List.length entries)
             ^ " files; all round-trip byte-exact: "
             ^ (if !ok then "yes" else "NO") ^ "\n")
  in
    if !ok then () else OS.Process.exit OS.Process.failure
  end
