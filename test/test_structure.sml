(* test_structure.sml -- assert the PK container layout: local file header,
   central directory file header, and end-of-central-directory record fields
   (APPNOTE 4.3.7 / 4.3.12 / 4.3.16). *)

structure StructureTests =
struct
  open Support

  val c1 = vec "alpha\n"
  val c2 = vec (String.concat (List.tabulate (40, fn _ => "beta-beta-beta\n")))

  fun run () =
    let
      val arc =
        Z.write { level = 6,
                  entries = [ Z.stored ("alpha.txt", c1),
                              Z.deflated ("beta.txt", c2) ] }
      val n = Word8Vector.length arc

      val _ = Harness.section "local file header (entry 0, stored)"
      val () = Harness.check "begins with local file header signature"
                 (rd32 (arc, 0) = 0x04034b50)
      val () = Harness.checkInt "lfh method = 0 (store)" (0, rd16 (arc, 0 + 8))
      val () = Harness.checkInt "lfh mod time zeroed" (0, rd16 (arc, 0 + 10))
      val () = Harness.checkInt "lfh mod date zeroed" (0, rd16 (arc, 0 + 12))
      val () = Harness.checkInt "lfh uncompressed size" (Word8Vector.length c1, rd32 (arc, 0 + 22))
      val () = Harness.checkInt "lfh compressed size = uncompressed (stored)"
                 (Word8Vector.length c1, rd32 (arc, 0 + 18))
      val () = Harness.checkInt "lfh file name length" (String.size "alpha.txt", rd16 (arc, 0 + 26))
      val () = Harness.checkInt "lfh extra field length 0" (0, rd16 (arc, 0 + 28))
      val () = Harness.checkString "lfh file name bytes"
                 ("alpha.txt", str (Word8VectorSlice.vector
                    (Word8VectorSlice.slice (arc, 30, SOME 9))))

      val _ = Harness.section "second local file header (deflated)"
      val lo2 = 30 + 9 + Word8Vector.length c1  (* after entry 0 header+name+data *)
      val () = Harness.check "entry 1 local file header signature"
                 (rd32 (arc, lo2) = 0x04034b50)
      val () = Harness.checkInt "lfh#1 method = 8 (deflate)" (8, rd16 (arc, lo2 + 8))
      val () = Harness.checkInt "lfh#1 uncompressed size" (Word8Vector.length c2, rd32 (arc, lo2 + 22))

      val _ = Harness.section "end of central directory record"
      val eocd = valOf (findSig (arc, 0x06054b50))
      val () = Harness.check "EOCD present" true
      val () = Harness.checkInt "EOCD is the final 22 bytes" (n - 22, eocd)
      val () = Harness.checkInt "EOCD entries on this disk" (2, rd16 (arc, eocd + 8))
      val () = Harness.checkInt "EOCD total entries" (2, rd16 (arc, eocd + 10))
      val () = Harness.checkInt "EOCD comment length 0" (0, rd16 (arc, eocd + 20))
      val cdSize = rd32 (arc, eocd + 12)
      val cdOff = rd32 (arc, eocd + 16)
      val () = Harness.check "EOCD central-dir offset within bounds" (cdOff < n)
      val () = Harness.checkInt "central dir + EOCD account for the tail"
                 (n, cdOff + cdSize + 22)

      val _ = Harness.section "central directory headers"
      val () = Harness.check "central dir starts with central signature"
                 (rd32 (arc, cdOff) = 0x02014b50)
      val () = Harness.checkInt "cdh#0 method = 0 (store)" (0, rd16 (arc, cdOff + 10))
      val () = Harness.checkInt "cdh#0 local header offset = 0" (0, rd32 (arc, cdOff + 42))
      val () = Harness.checkInt "cdh#0 file name length" (String.size "alpha.txt", rd16 (arc, cdOff + 28))
      val cdh1 = cdOff + 46 + String.size "alpha.txt"
      val () = Harness.check "cdh#1 central signature" (rd32 (arc, cdh1) = 0x02014b50)
      val () = Harness.checkInt "cdh#1 method = 8 (deflate)" (8, rd16 (arc, cdh1 + 10))
      val () = Harness.checkInt "cdh#1 local header offset = lo2"
                 (lo2, rd32 (arc, cdh1 + 42))

      val _ = Harness.section "empty archive structure"
      val emptyArc = Z.write { level = 6, entries = [] }
      val () = Harness.checkInt "empty archive is exactly an EOCD (22 bytes)"
                 (22, Word8Vector.length emptyArc)
      val () = Harness.check "empty archive EOCD signature" (rd32 (emptyArc, 0) = 0x06054b50)
      val () = Harness.checkInt "empty archive total entries" (0, rd16 (emptyArc, 0 + 10))
      val () = Harness.checkInt "read empty archive -> 0 entries"
                 (0, List.length (Z.entries (Z.read emptyArc)))
    in
      ()
    end
end
