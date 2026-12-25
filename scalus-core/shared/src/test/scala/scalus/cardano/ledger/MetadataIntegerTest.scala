package scalus.cardano.ledger

import scalus.serialization.cbor.Cbor
import scalus.utils.Hex.toHex

/** The ledger's `decodeMetadatum` (cardano-ledger-core, Metadata.hs) takes the integers from -2^64
  * to 2^64 - 1, and no big numbers.
  */
class MetadataIntegerTest extends RawTransactionTest {

    private val two63 = BigInt(1) << 63
    private val two64 = BigInt(1) << 64

    private def metadata(metadatum: String, version: ProtocolVersion) =
        decodeParts(Map.empty, "a0", isValid = true, s"a100$metadatum", version)

    private val large = Seq(
      "1b8000000000000000" -> two63,
      "1bffffffffffffffff" -> (two64 - 1),
      "3b8000000000000000" -> (-two63 - 1),
      "3bffffffffffffffff" -> -two64
    )

    private val small = Seq(
      "00" -> 0L,
      "20" -> -1L,
      "1b7fffffffffffffff" -> Long.MaxValue,
      "3b7fffffffffffffff" -> Long.MinValue
    )

    test("integers outside the range of a Long decode and encode again") {
        for (hex, value) <- large do
            for version <- ProtocolVersion.valentinePV +: conwayVersions do
                val decoded = metadata(hex, version).get.auxiliaryData.get.value.getMetadata
                assert(decoded == Map(Word64(0) -> Metadatum.LargeInt(value)))
            assert(Cbor.encode[Metadatum](Metadatum.LargeInt(value)).toHex == hex)
            assert(Metadatum.integer(value) == Metadatum.LargeInt(value))
    }

    test("they decode as an item of a list, a key and a value") {
        for (hex, value) <- large do
            val item = Metadatum.LargeInt(value)
            val decoded = metadata(s"82${hex}a1$hex$hex", ProtocolVersion.vanRossemPV)
            assert(
              decoded.get.auxiliaryData.get.value.getMetadata ==
                  Map(Word64(0) -> Metadatum.List(Vector(item, Metadatum.Map(Map(item -> item)))))
            )
    }

    test("integers in the range of a Long are an Int") {
        for (hex, value) <- small do
            val decoded = metadata(hex, ProtocolVersion.vanRossemPV)
            assert(
              decoded.get.auxiliaryData.get.value.getMetadata ==
                  Map(Word64(0) -> Metadatum.Int(value))
            )
            assert(Cbor.encode[Metadatum](Metadatum.Int(value)).toHex == hex)
            assert(Metadatum.integer(value) == Metadatum.Int(value))
            assertThrows[IllegalArgumentException](Metadatum.LargeInt(value))
    }

    test("integers past 64 bits and big numbers are refused") {
        for value <- Seq(two64, -two64 - 1) do
            assertThrows[IllegalArgumentException](Metadatum.LargeInt(value))
            assertThrows[IllegalArgumentException](Metadatum.integer(value))
        for hex <- Seq("c24101", "c2488000000000000000", "c34101", "c249010000000000000000") do
            for version <- conwayVersions do
                assertRefused(metadata(hex, version), "Unexpected data item", s"$hex, $version")
    }
}
