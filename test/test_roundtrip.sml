(* test_roundtrip.sml -- write -> read round-trips for Stored and Deflated
   entries, archive accessors, and write determinism. *)

structure RoundtripTests =
struct
  open Support

  val a = vec "Hello, ZIP!\n"
  (* repetitive payload so deflate actually shrinks it *)
  val b = vec (String.concat (List.tabulate (50, fn _ => "abcdefgh-0123456789\n")))
  val empty = vec ""

  fun run () =
    let
      val _ = Harness.section "round-trip: stored entries"
      val arc1 =
        Z.write { level = 6,
                  entries = [ Z.stored ("a.txt", a),
                              Z.stored ("dir/b.bin", b),
                              Z.stored ("empty", empty) ] }
      val r1 = Z.read arc1
      val () = Harness.checkInt "stored entry count" (3, List.length (Z.entries r1))
      val () = Harness.checkStringList "stored names"
                 (["a.txt", "dir/b.bin", "empty"], Z.names r1)
      val () = checkBytes "stored a.txt contents" (a, #contents (valOf (Z.find r1 "a.txt")))
      val () = checkBytes "stored b.bin contents" (b, #contents (valOf (Z.find r1 "dir/b.bin")))
      val () = checkBytes "stored empty contents" (empty, #contents (valOf (Z.find r1 "empty")))
      val () = checkMethod "stored method preserved" (Z.Stored, #method (valOf (Z.find r1 "a.txt")))

      val _ = Harness.section "round-trip: deflated entries"
      val arc2 =
        Z.write { level = 6,
                  entries = [ Z.deflated ("a.txt", a),
                              Z.deflated ("big.txt", b),
                              Z.deflated ("empty", empty) ] }
      val r2 = Z.read arc2
      val () = Harness.checkInt "deflated entry count" (3, List.length (Z.entries r2))
      val () = checkBytes "deflated a.txt contents" (a, #contents (valOf (Z.find r2 "a.txt")))
      val () = checkBytes "deflated big.txt contents" (b, #contents (valOf (Z.find r2 "big.txt")))
      val () = checkBytes "deflated empty contents" (empty, #contents (valOf (Z.find r2 "empty")))
      val () = checkMethod "deflated method preserved" (Z.Deflated, #method (valOf (Z.find r2 "big.txt")))

      val _ = Harness.section "deflate shrinks repetitive payload"
      (* the deflated archive should be smaller than the stored archive
         for the highly repetitive payload *)
      val storedB = Z.write { level = 6, entries = [ Z.stored ("big.txt", b) ] }
      val deflB   = Z.write { level = 6, entries = [ Z.deflated ("big.txt", b) ] }
      val () = Harness.check "deflated archive smaller than stored"
                 (Word8Vector.length deflB < Word8Vector.length storedB)

      val _ = Harness.section "mixed methods in one archive"
      val arc3 =
        Z.write { level = 9,
                  entries = [ Z.stored ("s", a), Z.deflated ("d", b) ] }
      val r3 = Z.read arc3
      val () = checkBytes "mixed stored contents" (a, #contents (valOf (Z.find r3 "s")))
      val () = checkBytes "mixed deflated contents" (b, #contents (valOf (Z.find r3 "d")))
      val () = checkMethod "mixed s is Stored" (Z.Stored, #method (valOf (Z.find r3 "s")))
      val () = checkMethod "mixed d is Deflated" (Z.Deflated, #method (valOf (Z.find r3 "d")))

      val _ = Harness.section "write is deterministic"
      val again = Z.write { level = 6,
                            entries = [ Z.stored ("a.txt", a),
                                        Z.stored ("dir/b.bin", b),
                                        Z.stored ("empty", empty) ] }
      val () = checkBytes "stored archive byte-identical on re-encode" (arc1, again)
      val again2 = Z.write { level = 6,
                             entries = [ Z.deflated ("a.txt", a),
                                         Z.deflated ("big.txt", b),
                                         Z.deflated ("empty", empty) ] }
      val () = checkBytes "deflated archive byte-identical on re-encode" (arc2, again2)

      val _ = Harness.section "find / accessors"
      val () = Harness.check "find missing -> NONE" (not (Option.isSome (Z.find r1 "nope")))
      val () = checkBytes "toBytes matches write"
                 (arc1, Z.toBytes { archive = Z.archive
                                      [ Z.stored ("a.txt", a),
                                        Z.stored ("dir/b.bin", b),
                                        Z.stored ("empty", empty) ],
                                    level = 6 })
    in
      ()
    end
end
