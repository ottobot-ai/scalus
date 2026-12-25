package scalus.cardano.ledger

/** The label of a metadatum is a `Word64` in the ledger, at every version (cardano-ledger-shelley
  * Shelley/TxAuxData.hs).
  */
class MetadataLabelTest extends RawTransactionTest {

    private val versions = ProtocolVersion.valentinePV +: conwayVersions

    /** The three forms of auxiliary data, with `label -> 0` as the metadata */
    private def forms(label: String): Seq[String] =
        Seq(s"a1${label}00", s"82a1${label}0080", s"d90103a100a1${label}00")

    private def decodeLabel(auxiliaryData: String, version: ProtocolVersion) =
        decodeParts(Map.empty, "a0", isValid = true, auxiliaryData, version)

    test("a negative metadata label is refused") {
        for
            // -1, -2^63 and -2^64
            label <- Seq("20", "3b7fffffffffffffff", "3bffffffffffffffff")
            form <- forms(label)
            version <- versions
        do assert(decodeLabel(form, version).isFailure, s"$form, $version")
        for form <- forms("20"); version <- versions do
            assertRefused(
              decodeLabel(form, version),
              "A Word64 must not be negative, got -1",
              s"$form, $version"
            )
    }

    test("the metadata labels 0, 2^63 and 2^64 - 1 decode") {
        for
            (label, expected) <- Seq(
              "00" -> BigInt(0),
              "1b8000000000000000" -> BigInt(2).pow(63),
              "1bffffffffffffffff" -> (BigInt(2).pow(64) - 1)
            )
            form <- forms(label)
            version <- versions
        do
            val metadata = decodeLabel(form, version).get.auxiliaryData.get.value.getMetadata
            assert(
              metadata == Map(Word64.fromBigInteger(expected.bigInteger) -> Metadatum.Int(0)),
              s"$form, $version"
            )
    }
}
