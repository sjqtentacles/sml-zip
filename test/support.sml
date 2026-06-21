(* support.sml -- shared helpers for the sml-zip test suites. *)

structure Support =
struct
  structure Z = Zip

  (* string <-> raw byte vector (byte-preserving) *)
  fun vec s = Byte.stringToBytes s
  fun str v = Byte.bytesToString v

  (* raw bytes -> lowercase hex, for failure messages / structure checks *)
  fun toHex v =
    String.concat
      (List.map
         (fn w =>
            let val n = Word8.toInt w
                fun d k = String.sub ("0123456789abcdef", k)
            in String.implode [d (n div 16), d (n mod 16)] end)
         (Word8Vector.foldr (op ::) [] v))

  (* compare two byte vectors, reporting hex on mismatch *)
  fun checkBytes name (expected, actual) =
    Harness.checkString name (toHex expected, toHex actual)

  (* little-endian readers over a Word8Vector (independent of the impl) *)
  fun rd8 (v, i) = Word8.toInt (Word8Vector.sub (v, i))
  fun rd16 (v, i) = rd8 (v, i) + rd8 (v, i + 1) * 256
  fun rd32 (v, i) =
    rd8 (v, i) + rd8 (v, i + 1) * 256
    + rd8 (v, i + 2) * 65536 + rd8 (v, i + 3) * 16777216

  (* read a 32-bit little-endian value as a Word32 (avoids Int overflow for
     values with the high bit set, e.g. CRC-32) *)
  fun rd32w (v, i) =
    let
      val a = Word32.fromInt (rd8 (v, i))
      val b = Word32.fromInt (rd8 (v, i + 1))
      val c = Word32.fromInt (rd8 (v, i + 2))
      val d = Word32.fromInt (rd8 (v, i + 3))
    in
      Word32.orb (a,
        Word32.orb (Word32.<< (b, 0w8),
          Word32.orb (Word32.<< (c, 0w16), Word32.<< (d, 0w24))))
    end

  fun w32hex w =
    let fun d k = String.sub ("0123456789abcdef", Word32.toInt (Word32.andb (Word32.>> (w, k), 0wxF)))
    in String.implode [d 0w28, d 0w24, d 0w20, d 0w16, d 0w12, d 0w8, d 0w4, d 0w0] end
  fun checkWord32 name (expected, actual) =
    Harness.checkString name (w32hex expected, w32hex actual)

  (* find the first byte offset of a 4-byte little-endian signature *)
  fun findSig (v, sg) =
    let
      val n = Word8Vector.length v
      fun loop i =
        if i + 4 > n then NONE
        else if rd32w (v, i) = Word32.fromInt sg then SOME i
        else loop (i + 1)
    in loop 0 end

  (* read a whole file as raw bytes *)
  fun readFileBytes path =
    let
      val s = BinIO.openIn path
      val v = BinIO.inputAll s
    in
      BinIO.closeIn s; v
    end

  val methodToString = fn Z.Stored => "Stored" | Z.Deflated => "Deflated"
  fun checkMethod name (expected, actual) =
    Harness.checkString name (methodToString expected, methodToString actual)

  (* canonical fixture content -- MUST stay byte-identical to the files that
     were zipped into test/fixtures/sample.zip *)
  val helloText = "Hello, ZIP from Standard ML!\n"
  val repeatLine = "The quick brown fox jumps over the lazy dog.\n"
  val repeatText = String.concat (List.tabulate (20, fn _ => repeatLine))
end
