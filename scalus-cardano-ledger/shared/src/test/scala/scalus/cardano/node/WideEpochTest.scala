package scalus.cardano.node

import scalus.cardano.ledger.*
import scalus.testing.kit.Party.{Bob, Charles}

/** The epoch of a pool retirement and the term of a committee member are any `EpochNo`, a `Word64`
  * (`RetirePool`, eras/shelley/impl/src/Cardano/Ledger/Shelley/TxCert.hs, and `UpdateCommittee`,
  * eras/conway/impl/src/Cardano/Ledger/Conway/Governance/Procedures.hs).
  */
class WideEpochTest extends BalancedTransactionTest {

    private val bobsPool = PoolKeyHash.fromByteString(Bob.addrKeyHash)

    for epoch <- Seq(Word64(1L << 63), Word64.MaxValue) do
        test(s"a proposal of a committee member until epoch $epoch is accepted") {
            val member = Credential.KeyHash(Charles.addrKeyHash)
            val action =
                GovAction.UpdateCommittee(None, Set.empty, Map(member -> epoch), UnitInterval.half)
            val deposit = params.govActionDeposit
            assert(failures(isValid = true, deposit)(proposal(deposit, action)) == Nil)
        }

        test(s"a pool retirement in epoch $epoch is checked in a valid transaction only") {
            val retirement = certificates(Seq(Certificate.PoolRetirement(bobsPool, epoch)))
            assert(failures(isValid = false, 0L)(retirement) == Nil)
            assert(
              failures(isValid = true, 0L)(retirement) == Seq("StakePoolNotRegisteredOnKeyPOOL")
            )
        }
}
