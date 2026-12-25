package scalus.cardano.ledger

import scalus.uplc.builtin.ByteString

/** The ledger's `decodeMetadatum` (cardano-ledger-core, Metadata.hs) takes bytes and text of at
  * most 64 bytes above protocol version 2, and of any size at it.
  */
class MetadataSizeTest extends RawTransactionTest {

    private val versions = ProtocolVersion.valentinePV +: conwayVersions

    private def metadata(metadatum: String, version: ProtocolVersion, isValid: Boolean = true) =
        decodeParts(Map.empty, "a0", isValid, s"a100$metadatum", version)

    private def bytes(size: Int) = f"58$size%02x" + "61" * size
    private def text(size: Int) = f"78$size%02x" + "61" * size

    private val tooLong = Seq(
      "Bytes" -> bytes(65),
      "Bytes" -> s"5f${bytes(64)}4161ff",
      "Text" -> text(65),
      "Text" -> s"7f${text(64)}6161ff",
      // 22 characters of 3 bytes
      "Text" -> ("7842" + "e282ac" * 22)
    )

    test("bytes and text of more than 64 bytes are refused wherever metadata holds them") {
        for
            (what, metadatum) <- tooLong
            held <- Seq(
              metadatum,
              s"81$metadatum",
              s"a1${metadatum}00",
              s"a100$metadatum",
              // the second entry of the key replaces the first
              s"a200${metadatum}0000"
            )
            version <- versions
        do assertRefused(metadata(held, version), s"$what in metadata", s"$held, $version")
    }

    test("they are refused when `isValid` is false") {
        for
            (what, metadatum) <- tooLong
            version <- conwayVersions.filter(_ < ProtocolVersion.dijkstraPV)
        do assertRefused(metadata(metadatum, version, isValid = false), s"$what in metadata", "")
    }

    test("bytes and text of 64 bytes decode") {
        val expectedBytes = Metadatum.Bytes(ByteString.fromHex("61" * 64))
        val expectedText = Metadatum.Text("a" * 64)
        for
            (metadatum, expected) <- Seq(
              bytes(64) -> expectedBytes,
              s"5f${bytes(63)}4161ff" -> expectedBytes,
              text(64) -> expectedText,
              s"7f${text(63)}6161ff" -> expectedText
            )
            version <- versions
        do
            val decoded = metadata(metadatum, version).get.auxiliaryData.get.value.getMetadata
            assert(decoded == Map(Word64(0) -> expected))
    }

    test("at protocol version 2 longer ones decode") {
        import scalus.serialization.cbor.Cbor
        import scalus.utils.Hex.hexToBytes
        given ProtocolVersion = ProtocolVersion(2, 0)
        for (_, metadatum) <- tooLong do
            assert(Cbor.decode[AuxiliaryData](s"a100$metadatum".hexToBytes).getMetadata.size == 1)
    }
}
