package scalus.cardano.ledger

/** The term of a committee member that a proposal adds ends at an `EpochNo`, a `Word64`, in the
  * ledger (`UpdateCommittee`, Conway/Governance/Procedures.hs).
  */
class CommitteeTermTest extends RawTransactionTest {

    private def update(epoch: String) =
        proposal(s"8504f680a18200581c$keyHash${epoch}d81e820102")

    test("a committee member with a term that ends below 0 is refused") {
        for epoch <- Seq("20", "3b7fffffffffffffff") do
            assertRefused(update(epoch), "An epoch number must not be negative")
    }

    // the ledger accepts up to 2^64 - 1, which a Long cannot hold
    test("a committee member with a term that ends at 0 and Long.MaxValue decodes") {
        for (hex, epoch) <- Seq("00" -> 0L, "1b7fffffffffffffff" -> Long.MaxValue) do
            assertDecodes(update(hex))(
              _.proposalProcedures.toSeq.map(_.govAction).exists {
                  case GovAction.UpdateCommittee(_, _, added, _) => added.values.toSeq == Seq(epoch)
                  case _                                         => false
              }
            )
    }
}
