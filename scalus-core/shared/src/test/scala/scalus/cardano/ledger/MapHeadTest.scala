package scalus.cardano.ledger

/** The ledger takes an output and the redeemers for a map by `peekTokenType`, whose `TypeMapLen`
  * leaves out a map with its length in 8 bytes (cardano-ledger-babbage Babbage/TxOut.hs and
  * cardano-ledger-alonzo Alonzo/TxWits.hs). Such a map reads as the list form, which fails.
  */
class MapHeadTest extends RawTransactionTest {

    /** Ways to write the head of a map of 2, and of 1, entries: in 1, 2, 3 and 5 bytes */
    private val short = Seq("a2" -> "a1", "b802" -> "b801", "b90002" -> "b90001") :+
        "ba00000002" -> "ba00000001"

    private def output(head: String) = s"${head}00581d61${keyHash}0101"

    /** An output, and a collateral return output */
    private def outputs(head: String): Seq[(Int, String)] =
        Seq(1 -> s"81${output(head)}", 16 -> output(head))

    private def redeemers(head: String, version: ProtocolVersion) =
        decodeParts(Map.empty, s"a105${head}8200008200820102", isValid = true, "f6", version)

    test("an output and redeemers in a map with their length in 8 bytes is refused") {
        val reason = "Expected a map whose length is not in 8 bytes"
        for field <- outputs("bb0000000000000002") do assertRefused(field, reason)
        for version <- conwayVersions do
            assertRefused(redeemers("bb0000000000000001", version), reason, s"$version")
    }

    test("an output and redeemers in a map with a shorter or an indefinite length decode") {
        for (two, one) <- short do
            for field <- outputs(two) do assertDecodes(field)()
            for version <- conwayVersions do assert(redeemers(one, version).isSuccess, one)
        assertDecodes(16 -> (output("bf") + "ff"))()
        for version <- conwayVersions do
            val tx = decodeParts(
              Map.empty,
              "a105bf8200008200820102ff",
              isValid = true,
              "f6",
              version
            )
            assert(tx.isSuccess)
    }

    test("a map that the ledger reads without a peek decodes with its length in 8 bytes") {
        assertDecodes(5 -> s"bb0000000000000001${account}00")()
    }
}
