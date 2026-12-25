package scalus.cardano.ledger

/** The term of a committee member that a proposal adds ends at an `EpochNo`, a `Word64`, in the
  * ledger (`UpdateCommittee`, Conway/Governance/Procedures.hs).
  */
class CommitteeTermTest extends RawTransactionTest {

    private def update(epoch: String) =
        proposal(s"8504f680a18200581c$keyHash${epoch}d81e820102")

    test("a committee member with a term that ends below 0 is refused") {
        for epoch <- Seq("20", "3b7fffffffffffffff") do
            assertRefused(update(epoch), "A Word64 must not be negative")
    }

    test("a committee member with a term that ends at 0, 2^63 and 2^64 - 1 decodes") {
        for (hex, epoch) <- Seq(
              "00" -> Word64.Zero,
              "1b8000000000000000" -> Word64(1L << 63),
              "1bffffffffffffffff" -> Word64.MaxValue
            )
        do
            assertDecodes(update(hex))(
              _.proposalProcedures.toSeq.map(_.govAction).exists {
                  case GovAction.UpdateCommittee(_, _, added, _) => added.values.toSeq == Seq(epoch)
                  case _                                         => false
              }
            )
    }
}
