package scalus.cardano.ledger

/** The ledger's `decodeString` (cardano-ledger-binary, Decoding/Decoder.hs) fails on bytes that are
  * not UTF-8, at every version.
  */
class TextDecodingTest extends RawTransactionTest {

    private val versions = ProtocolVersion.valentinePV +: conwayVersions

    private def text(bytes: String): String = f"${0x60 + bytes.length / 2}%02x$bytes"

    /** The places of a body that hold text */
    private def fields(text: String): Seq[(String, (Int, String))] = {
        val anchor = s"82${text}5820$hash32"
        Seq(
          "the URL of a pool's metadata" -> poolRegistration(metadata = s"82${text}5820$hash32"),
          "the DNS name of a single host" -> poolRegistration(relays = s"818301f6$text"),
          "the DNS name of a multi host" -> poolRegistration(relays = s"818202$text"),
          "the anchor of a DRep" -> (4 ->
              s"d901028184108200581c${keyHash}00$anchor"),
          "the anchor of a proposal" -> (20 ->
              s"d90102818400${account}8106$anchor"),
          "the anchor of a constitution" -> proposal(s"8305f682${anchor}f6"),
          "the anchor of a vote" -> (19 ->
              s"a18202581c${keyHash}a1825820${hash32}008201$anchor")
        )
    }

    private def metadata(metadatum: String, version: ProtocolVersion) =
        decodeParts(Map.empty, "a0", isValid = true, s"a100$metadatum", version)

    private val notUtf8 = Seq(
      "ff",
      "80", // a continuation byte alone
      "c3", // cut short
      "c0af", // longer than needed
      "eda080", // a surrogate
      "f4908080" // above U+10FFFF
    )

    test("text that is not UTF-8 is refused in the body") {
        for bytes <- notUtf8; (place, field) <- fields(text(s"61$bytes")) do
            assertRefused(field, "Text is not valid UTF-8")
    }

    test("text that is not UTF-8 is refused in metadata, also in a chunk") {
        for
            bytes <- notUtf8
            // the last splits a character that is valid as a whole
            metadatum <- Seq(
              text(bytes),
              s"81${text(bytes)}",
              s"7f${text(bytes)}ff",
              "7f61c361a9ff"
            )
            version <- versions
        do
            assertRefused(
              metadata(metadatum, version),
              "Text is not valid UTF-8",
              s"$metadatum, $version"
            )
    }

    test("text of one to four bytes a character decodes") {
        val bytes = "61c3a9e282acf09f9880efbfbdf48fbfbf"
        val expected = "a\u00e9\u20ac\ud83d\ude00\ufffd\udbff\udfff"
        for (_, field) <- fields(text(bytes)) do assertDecodes(field)()
        for metadatum <- Seq(text(bytes), s"7f${text(bytes)}ff", s"7f6161${text(bytes.drop(2))}ff")
        do
            for version <- versions do
                val decoded = metadata(metadatum, version).get.auxiliaryData.get.value.getMetadata
                assert(decoded == Map(Word64(0) -> Metadatum.Text(expected)))
    }
}
