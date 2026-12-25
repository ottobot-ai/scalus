package scalus.cardano.node

import scalus.cardano.ledger.*
import scalus.testing.kit.Party.{Bob, Charles}
import scalus.uplc.builtin.ByteString

/** The terms of a fraction are any `Word64` (`BoundedRatio b Word64`,
  * libs/cardano-ledger-core/src/Cardano/Ledger/BaseTypes.hs).
  */
class WideFractionTest extends BalancedTransactionTest {

    private val proposalDeposit = params.govActionDeposit

    for denominator <- Seq(BigInt(2).pow(63), BigInt(10).pow(19), BigInt(2).pow(64) - 1) do {
        val small = UnitInterval(1, denominator)
        val interval = NonNegativeInterval(denominator, 3)

        test(s"a pool margin of 1/$denominator is accepted") {
            val registration = Certificate.PoolRegistration(
              operator = Bob.addrKeyHash,
              vrfKeyHash = VrfKeyHash.fromByteString(ByteString.fill(32, 1)),
              pledge = Coin.zero,
              cost = Coin.ada(500),
              margin = small,
              rewardAccount = account,
              poolOwners = Set(Bob.addrKeyHash),
              relays = IndexedSeq.empty,
              poolMetadata = None
            )
            assert(
              failures(isValid = true, params.stakePoolDeposit)(
                certificates(Seq(registration))
              ) == Nil
            )
        }

        test(s"a committee threshold of 1/$denominator is accepted") {
            val member = Credential.KeyHash(Charles.addrKeyHash)
            val term = Word64(env.slotConfig.epochOf(0) + 10_000)
            val action = GovAction.UpdateCommittee(None, Set.empty, Map(member -> term), small)
            assert(
              failures(isValid = true, proposalDeposit)(proposal(proposalDeposit, action)) == Nil
            )
        }

        test(s"parameters with $denominator in a fraction are accepted") {
            val update = ProtocolParamUpdate(
              poolPledgeInfluence = Some(interval),
              expansionRate = Some(small),
              treasuryGrowthRate = Some(small),
              executionCosts = Some(ExUnitPrices(interval, interval)),
              poolVotingThresholds = Some(PoolVotingThresholds(small, small, small, small, small)),
              drepVotingThresholds = Some(
                DRepVotingThresholds(
                  small,
                  small,
                  small,
                  small,
                  small,
                  small,
                  small,
                  small,
                  small,
                  small
                )
              ),
              minFeeRefScriptCoinsPerByte = Some(interval)
            )
            val action = GovAction.ParameterChange(None, update, None)
            assert(
              failures(isValid = true, proposalDeposit)(proposal(proposalDeposit, action)) == Nil
            )
            val changed = update.applyTo(params)
            assert(changed.monetaryExpansion == small)
            assert(changed.minFeeRefScriptCostPerByte == interval)
            assert(
              ProtocolParams.fromCardanoCliJson(ProtocolParams.toCardanoCliJson(changed)) == changed
            )
        }
    }
}
