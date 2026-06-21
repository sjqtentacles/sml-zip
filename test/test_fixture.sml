(* test_fixture.sml -- read a REAL .zip produced by the system `zip` command
   (committed at test/fixtures/sample.zip) and assert the reader extracts the
   original file contents byte-exact. This proves interop with a real ZIP
   writer, including the deflate (method 8) decode path. *)

structure FixtureTests =
struct
  open Support

  val path = "test/fixtures/sample.zip"

  fun run () =
    let
      val _ = Harness.section "read real .zip fixture (system `zip`)"
      val raw = readFileBytes path
      val arc = Z.read raw

      val () = Harness.checkInt "fixture entry count" (2, List.length (Z.entries arc))

      val hello = valOf (Z.find arc "hello.txt")
      val () = checkBytes "fixture hello.txt byte-exact" (vec helloText, #contents hello)
      val () = checkMethod "fixture hello.txt stored" (Z.Stored, #method hello)

      val repeat = valOf (Z.find arc "repeat.txt")
      val () = checkBytes "fixture repeat.txt byte-exact" (vec repeatText, #contents repeat)
      val () = checkMethod "fixture repeat.txt deflated" (Z.Deflated, #method repeat)

      val _ = Harness.section "re-pack fixture entries and re-read"
      (* take what we read from the real zip, write it back out with our own
         writer, and confirm it still round-trips *)
      val rebuilt = Z.write { level = 6, entries = Z.entries arc }
      val arc2 = Z.read rebuilt
      val () = checkBytes "re-packed hello.txt byte-exact"
                 (vec helloText, #contents (valOf (Z.find arc2 "hello.txt")))
      val () = checkBytes "re-packed repeat.txt byte-exact"
                 (vec repeatText, #contents (valOf (Z.find arc2 "repeat.txt")))
    in
      ()
    end
end
