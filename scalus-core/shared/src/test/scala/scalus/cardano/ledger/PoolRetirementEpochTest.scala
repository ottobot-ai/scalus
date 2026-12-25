package scalus.cardano.ledger

/** The epoch of a pool retirement is an `EpochNo`, a `Word64`, in the ledger at every version
  * (`poolTxCertDecoder`, Shelley/TxCert.hs).
  */
class PoolRetirementEpochTest extends RawTransactionTest {

    private val versions = ProtocolVersion.valentinePV +: conwayVersions
    private def retirement(epoch: String) = 4 -> s"818304581c$keyHash$epoch"

    test("a pool retirement in an epoch below 0 is refused") {
        for epoch <- Seq("20", "3b7fffffffffffffff") do
            assertRefused(retirement(epoch), "A Word64 must not be negative", versions)
    }

    test("a pool retirement in the epoch 0, 2^63 and 2^64 - 1 decodes") {
        for (hex, epoch) <- Seq(
              "00" -> Word64.Zero,
              "1b8000000000000000" -> Word64(1L << 63),
              "1bffffffffffffffff" -> Word64.MaxValue
            )
        do
            assertDecodes(retirement(hex), versions)(
              _.certificates.toSeq.exists {
                  case Certificate.PoolRetirement(_, epochNo) => epochNo == epoch
                  case _                                      => false
              }
            )
    }
}
