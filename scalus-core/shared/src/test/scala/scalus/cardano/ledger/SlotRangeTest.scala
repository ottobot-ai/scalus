package scalus.cardano.ledger

import io.bullet.borer.Cbor
import scalus.cardano.onchain.plutus.v1.{Interval, IntervalBound}
import scalus.json.Json
import scalus.uplc.builtin.ByteString

import scala.util.Try

/** A slot is a `Word64` in the ledger, at every version (`SlotNo` in the validity interval of a
  * transaction and in a native script, cardano-ledger-allegra Allegra/Scripts.hs).
  */
class SlotRangeTest extends RawTransactionTest {

    private val versions = ProtocolVersion.valentinePV +: conwayVersions

    /** -1, -2^63, -2^63 - 1 and -2^64 */
    private val negative =
        Seq("20", "3b7fffffffffffffff", "3b8000000000000000", "3bffffffffffffffff")

    /** Decodes a native script, `[tag, slot]`, held in `depth` scripts of all */
    private def script(tag: Int, slot: String, depth: Int, version: ProtocolVersion) =
        Try(
          Timelock.fromCbor(
            ByteString.fromHex("820181" * depth + s"820$tag$slot").bytes,
            version
          )
        )

    test("a negative time to live and a negative validity start are refused") {
        for slot <- negative; key <- Seq(3, 8) do
            for version <- versions; isValid <- Seq(true, false) do
                assert(decode(Map(key -> slot), isValid, version).isFailure, s"$key $slot $version")
        assertRefused(3 -> "20", "A Word64 must not be negative, got -1", versions)
        assertRefused(8 -> "20", "A Word64 must not be negative, got -1", versions)
    }

    test("a native script with a negative slot is refused") {
        for tag <- Seq(4, 5); slot <- negative; depth <- Seq(0, 1); version <- versions do
            assert(script(tag, slot, depth, version).isFailure, s"$tag $slot $depth $version")
    }

    test("the slots from 0 to 2^64 - 1 decode and are written back as they were read") {
        for bytes <- Seq("00", "1b7fffffffffffffff", "1b8000000000000000", "1bffffffffffffffff")
        do
            val expected = Cbor.decode(ByteString.fromHex(bytes).bytes).to[Word64].value
            assertDecodes(3 -> bytes, versions)(_.ttl.contains(expected))
            assertDecodes(8 -> bytes, versions)(_.validityStartSlot.contains(expected))
            for version <- versions; tag <- Seq(4, 5) do
                val read = script(tag, bytes, 0, version).get
                assert(
                  read ==
                      (if tag == 4 then Timelock.TimeStart(expected)
                       else Timelock.TimeExpire(expected))
                )
                assert(ByteString.fromArray(read.toCbor).toHex == s"820$tag$bytes")
        assert(Word64.MaxValue.toString == "18446744073709551615")
    }

    test("a slot from 2^64 is refused") {
        for version <- versions; key <- Seq(3, 8) do
            assert(
              decode(Map(key -> "c249010000000000000000"), isValid = true, version).isFailure
            )
    }

    test("the slots of an interval and of a native script are compared without a sign") {
        val low = Word64(100)
        val high = Word64(1L << 63)
        assert(ValidityInterval(None, Some(high)).contains(100))
        assert(!ValidityInterval(Some(high), None).contains(100))
        val until = ValidityInterval(Some(low), Some(high))
        assert(Timelock.TimeExpire(high).evaluate(Set.empty, until))
        assert(Timelock.TimeExpire(Word64.MaxValue).evaluate(Set.empty, until))
        assert(!Timelock.TimeExpire(low).evaluate(Set.empty, until))
        assert(!Timelock.TimeStart(high).evaluate(Set.empty, until))
        assert(Timelock.TimeStart(low).evaluate(Set.empty, ValidityInterval(Some(high), None)))
    }

    test("the time of a slot from 2^63 in a script context is exact") {
        val config = SlotConfig.mainnet
        val range = LedgerToPlutusTranslation.getInterval(
          Some(Word64(config.zeroSlot + 1)),
          Some(Word64.MaxValue),
          config,
          MajorProtocolVersion.plominPV
        )
        val end = BigInt(2).pow(64) - 1
        assert(
          range == Interval(
            IntervalBound.finiteInclusive(BigInt(config.zeroTime + 1000)),
            IntervalBound.finiteExclusive(
              BigInt(config.zeroTime) + (end - config.zeroSlot) * 1000
            )
          )
        )
    }

    test("a number in the JSON of a native script is the integer of its text") {
        def after(slot: String) = Timelock.fromBlockfrostJson(s"""{"type":"after","slot":$slot}""")
        def atLeast(count: String) = Timelock.fromBlockfrostJson(
          s"""{"type":"all","scripts":[{"type":"atLeast","required":$count,"scripts":[]}]}"""
        )
        for slot <- Seq("4611686018427387904", "4611686018427388000", "18446744073709551615") do
            assert(after(slot) == Timelock.TimeStart(Word64.fromUnsignedString(slot)))
        assert(
          atLeast("9223372036854775807") ==
              Timelock.AllOf(IndexedSeq(Timelock.MOf(Long.MaxValue, IndexedSeq.empty)))
        )
        for refused <- Seq("18446744073709551616", "-1", "1.5", "1e999999999", "null") do
            assertThrows[Exception](after(refused))
        assertThrows[Exception](atLeast("9223372036854775808"))
        assert(after("0e1025") == Timelock.TimeStart(Word64.Zero))
        // Blockfrost's JSON may have a slot in a string, as the writer makes it, and Ogmios's not
        assert(after("\"7\"") == Timelock.TimeStart(Word64(7)))
        assertThrows[Exception](Timelock.fromOgmiosJson("""{"clause":"after","slot":"7"}"""))
    }

    test("the JSON of a native script keeps a slot from 2^63") {
        for slot <- Seq(Word64(100), Word64((1L << 53) + 1), Word64(1L << 63), Word64.MaxValue) do
            val script = Timelock.AllOf(
              IndexedSeq(Timelock.TimeStart(slot), Timelock.TimeExpire(slot))
            )
            val json = upickle.default.write(script)(using Timelock.blockfrostReadWriter)
            assert(Timelock.fromBlockfrostJson(json) == script)
            // the numbers of Blockfrost and Ogmios
            assert(
              Timelock.readBlockfrost(Json.read(s"""{"type": "after", "slot": $slot}""")) ==
                  Timelock.TimeStart(slot)
            )
            assert(
              Timelock.fromOgmiosJson(s"""{"clause": "before", "slot": $slot}""") ==
                  Timelock.TimeExpire(slot)
            )
    }
}
