package scalus.cardano.ledger

/** The epoch of a pool retirement is an `EpochNo`, a `Word64`, in the ledger at every version
  * (`poolTxCertDecoder`, Shelley/TxCert.hs).
  */
class PoolRetirementEpochTest extends RawTransactionTest {

    private val versions = ProtocolVersion.valentinePV +: conwayVersions
    private def retirement(epoch: String) = 4 -> s"818304581c$keyHash$epoch"

    test("a pool retirement in an epoch below 0 is refused") {
        for epoch <- Seq("20", "3b7fffffffffffffff") do
            assertRefused(retirement(epoch), "An epoch number must not be negative", versions)
    }

    // the ledger accepts up to 2^64 - 1, which a Long cannot hold
    test("a pool retirement in the epoch 0 and Long.MaxValue decodes") {
        for (hex, epoch) <- Seq("00" -> 0L, "1b7fffffffffffffff" -> Long.MaxValue) do
            assertDecodes(retirement(hex), versions)(
              _.certificates.toSeq.exists {
                  case Certificate.PoolRetirement(_, epochNo) => epochNo == epoch
                  case _                                      => false
              }
            )
    }
}
