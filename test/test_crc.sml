(* test_crc.sml -- the CRC-32 stored in the local file header and central
   directory must equal Crc32.crc of the entry's uncompressed bytes, for both
   Stored and Deflated methods. Also checks tamper detection on read. *)

structure CrcTests =
struct
  open Support

  val payload = vec (String.concat (List.tabulate (30, fn _ => "crc-check-payload-line\n")))

  fun run () =
    let
      val _ = Harness.section "CRC-32 correctness in headers"
      val want = Crc32.crc (str payload)

      val storedArc = Z.write { level = 6, entries = [ Z.stored ("p", payload) ] }
      val loS = valOf (findSig (storedArc, 0x04034b50))
      (* CRC-32 lives at +14 in a local header, +16 in a central dir header. *)
      val () = checkWord32 "stored local-header CRC matches Crc32"
                 (want, rd32w (storedArc, loS + 14))
      val ceS = valOf (findSig (storedArc, 0x02014b50))
      val () = checkWord32 "stored central-dir CRC matches Crc32"
                 (want, rd32w (storedArc, ceS + 16))

      val deflArc = Z.write { level = 6, entries = [ Z.deflated ("p", payload) ] }
      val loD = valOf (findSig (deflArc, 0x04034b50))
      val () = checkWord32 "deflated local-header CRC matches Crc32"
                 (want, rd32w (deflArc, loD + 14))
      val ceD = valOf (findSig (deflArc, 0x02014b50))
      val () = checkWord32 "deflated central-dir CRC matches Crc32"
                 (want, rd32w (deflArc, ceD + 16))

      (* local and central CRC fields must agree with each other *)
      val () = checkWord32 "stored local CRC = central CRC"
                 (rd32w (storedArc, loS + 14), rd32w (storedArc, ceS + 16))

      (* known CRC-32 vector: crc32("123456789") = 0xCBF43926 *)
      val () = Harness.checkString "Crc32 sanity (\"123456789\")"
                 ("cbf43926", Crc32.crcHex "123456789")

      val _ = Harness.section "read verifies CRC-32 (tamper detection)"
      (* flip a byte in the stored data region and confirm read rejects it.
         For a single stored entry the data starts after the 30-byte header +
         1-byte name. *)
      val n = Word8Vector.length storedArc
      val tampered =
        Word8Vector.tabulate
          (n, fn i =>
             if i = loS + 30 + 1
             then Word8.xorb (Word8Vector.sub (storedArc, i), 0wxFF)
             else Word8Vector.sub (storedArc, i))
      val () = Harness.checkRaises "read raises on CRC mismatch"
                 (fn () => Z.read tampered)
    in
      ()
    end
end
