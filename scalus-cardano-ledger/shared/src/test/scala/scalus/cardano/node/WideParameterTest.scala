package scalus.cardano.node

import scalus.cardano.ledger.*

/** A proposal can set the `Word32` parameters of `ConwayPParams`
  * (eras/conway/impl/src/Cardano/Ledger/Conway/PParams.hs) up to 2^32 - 1.
  */
class WideParameterTest extends BalancedTransactionTest {

    for value <- Seq(1L << 31, (1L << 32) - 1) do
        test(s"a proposal that sets the 32 bit parameters to $value is accepted") {
            val update = ProtocolParamUpdate(
              maxBlockBodySize = Some(value),
              maxTxSize = Some(value),
              maxEpoch = Some(value),
              maxValueSize = Some(value),
              committeeTermLimit = Some(value),
              governanceActionValidityPeriod = Some(value),
              drepInactivityPeriod = Some(value)
            )
            val deposit = params.govActionDeposit
            val change = proposal(deposit, GovAction.ParameterChange(None, update, None))
            assert(failures(isValid = true, deposit)(change) == Nil)
        }
}
