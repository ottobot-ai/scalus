package scalus.cardano.ledger

import scalus.uplc.builtin.ByteString

import scala.util.Try

/** A slot is a `Word64` in the ledger, at every version (`SlotNo` in the validity interval of a
  * transaction and in a native script, cardano-ledger-allegra Allegra/Scripts.hs).
  */
class NegativeSlotTest extends RawTransactionTest {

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
        assertRefused(3 -> "20", "The time to live must not be negative, got -1", versions)
        assertRefused(8 -> "20", "The validity start must not be negative, got -1", versions)
    }

    test("a native script with a negative slot is refused") {
        for tag <- Seq(4, 5); slot <- negative; depth <- Seq(0, 1); version <- versions do
            assert(script(tag, slot, depth, version).isFailure, s"$tag $slot $depth $version")
    }

    test("the slots 0 and 2^63 - 1 decode, and a time to live of 2^64 - 1") {
        val last = "1b7fffffffffffffff"
        for (slot, expected) <- Seq("00" -> 0L, last -> Long.MaxValue) do
            assertDecodes(3 -> slot, versions)(_.ttl.contains(expected))
            assertDecodes(8 -> slot, versions)(_.validityStartSlot.contains(expected))
            for version <- versions do
                assert(script(4, slot, 0, version).get == Timelock.TimeStart(expected))
                assert(script(5, slot, 0, version).get == Timelock.TimeExpire(expected))
        // kept as the `Long` of the same bits
        assertDecodes(3 -> "1bffffffffffffffff", versions)(_.ttl.contains(-1L))
    }
}
