package scalus.cardano.ledger

import scalus.uplc.builtin.ByteString

/** The count of an "at least" script is an `Int`, 64 bits with a sign, in the ledger
  * (`TimelockMOf`, cardano-ledger-allegra Allegra/Scripts.hs), and may be negative or above the
  * number of scripts.
  */
class NativeScriptCountTest extends RawTransactionTest {

    private val versions = ProtocolVersion.valentinePV +: conwayVersions
    private val anyTime = "82051bffffffffffffffff"

    private def script(count: String, version: ProtocolVersion) =
        Timelock.fromCbor(ByteString.fromHex(s"8303${count}81$anyTime").bytes, version)

    private val counts = Seq(
      "3b7fffffffffffffff" -> Long.MinValue,
      "3a80000000" -> (-(1L << 31) - 1),
      "1a80000000" -> (1L << 31),
      "1b0000000100000000" -> (1L << 32),
      "1b7fffffffffffffff" -> Long.MaxValue
    )

    test("an at least script decodes with every 64 bit count and is written back as it was read") {
        for (bytes, count) <- counts; version <- versions do
            val read = script(bytes, version)
            assert(read == Timelock.MOf(count, IndexedSeq(Timelock.TimeExpire(Word64.MaxValue))))
            assert(ByteString.fromArray(read.toCbor).toHex == s"8303${bytes}81$anyTime")
    }

    test("an at least script holds when its count is not above the scripts that hold") {
        for (bytes, count) <- counts do
            val holds = script(bytes, ProtocolVersion.conwayPV)
                .evaluate(Set.empty, ValidityInterval(None, Some(Word64.One)))
            assert(holds == count <= 0, s"$count")
    }

    test("a count outside 64 bits is refused") {
        for count <- Seq("1b8000000000000000", "3b8000000000000000"); version <- versions do
            assertThrows[Exception](script(count, version))
    }

    test("the JSON of a native script keeps a wide count") {
        for (_, count) <- counts do
            val script = Timelock.MOf(count, IndexedSeq.empty)
            val json = upickle.default.write[Timelock](script)(using Timelock.blockfrostReadWriter)
            assert(Timelock.fromBlockfrostJson(json) == script)
            // the numbers of Ogmios
            assert(
              Timelock.fromOgmiosJson(
                s"""{"clause": "some", "atLeast": $count, "from": []}"""
              ) == script
            )
    }
}
