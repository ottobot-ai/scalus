package scalus.cardano.ledger

/** The index of a redeemer is a `Word32` in the ledger (`AsIx Word32` in cardano-ledger-conway,
  * Conway/Scripts.hs), in the map form as in the array form.
  */
class RedeemerIndexTest extends RawTransactionTest {

    private def decodeRedeemers(redeemers: String, isValid: Boolean, version: ProtocolVersion) =
        decodeParts(Map.empty, s"a105$redeemers", isValid, "f6", version)

    /** A map with the key `[spend, index]` */
    private def mapForm(index: String): String = s"a18200${index}8200820102"

    /** The versions that read the array form */
    private val arrayVersions = conwayVersions.filter(_ < ProtocolVersion.dijkstraPV)

    test("a redeemer index below 0 or from 2^32 is refused") {
        for index <- Seq("20", "3a7fffffff", "1b0000000100000000"); isValid <- Seq(true, false) do
            for version <- conwayVersions do
                assertRefused(
                  decodeRedeemers(mapForm(index), isValid, version),
                  "The index of a redeemer must be between 0 and 2^32 - 1",
                  s"$index, $version"
                )
            for version <- arrayVersions do
                assert(decodeRedeemers(s"818400${index}00820102", isValid, version).isFailure)
    }

    test("the redeemer indices 0, 2^31 and 2^32 - 1 decode") {
        for (index, expected) <- Seq(
              "00" -> 0L,
              "1a80000000" -> (1L << 31),
              "1affffffff" -> ((1L << 32) - 1)
            )
        do
            for version <- conwayVersions do
                val tx = decodeRedeemers(mapForm(index), isValid = true, version).get
                assert(tx.witnessSet.redeemers.get.value.toSeq.map(_.index) == Seq(expected))
            for version <- arrayVersions do
                val tx = decodeRedeemers(s"818400${index}00820102", isValid = true, version).get
                assert(tx.witnessSet.redeemers.get.value.toSeq.map(_.index) == Seq(expected))
    }
}
