package scalus.cardano.node

import scalus.cardano.address.{Network, StakeAddress, StakePayload}
import scalus.cardano.ledger.*
import scalus.serialization.cbor.Cbor
import scalus.testing.kit.Party.*
import scalus.utils.Hex.{hexToBytes, toHex}

import scala.util.Try

/** The protocol version of a hard fork proposal: in the ledger the major version starts at 0 and
  * the minor one is a `Word32` (`ProtVer` in cardano-ledger-core, BaseTypes.hs). The governance
  * rules compare them with the current version, and they do not run for a phase-2-invalid
  * transaction.
  */
class HardForkVersionTest extends BalancedTransactionTest {

    private val versions = Seq(
      "820000" -> ProtocolVersion(0, 0),
      "820b1a7fffffff" -> ProtocolVersion(11, Int.MaxValue),
      "820b1a80000000" -> ProtocolVersion(11, 1L << 31),
      "820b1affffffff" -> ProtocolVersion(11, (1L << 32) - 1)
    )

    test("a version decodes, and encodes again") {
        for (hex, version) <- versions do
            assert(Cbor.decode[ProtocolVersion](hex.hexToBytes) == version)
            assert(Cbor.encode(version).toHex == hex)
    }

    test("a minor version from 2^32 fails to decode, and so does a negative one") {
        for hex <- Seq("820b1b0000000100000000", "820b20", "822000") do
            assert(Try(Cbor.decode[ProtocolVersion](hex.hexToBytes)).isFailure, hex)
    }

    private def proposal(version: ProtocolVersion)(body: TransactionBody): TransactionBody = {
        val bob = StakeKeyHash.fromByteString(Bob.addrKeyHash)
        val procedure = ProposalProcedure(
          deposit = params.govActionDeposit,
          rewardAccount = RewardAccount(StakeAddress(Network.Mainnet, StakePayload.Stake(bob))),
          govAction = GovAction.HardForkInitiation(None, version),
          anchor = Anchor("https://example.org", DataHash.fromHex("00" * 32))
        )
        body.copy(proposalProcedures = TaggedOrderedSet.from(Seq(procedure)))
    }

    for (_, version) <- versions do {
        test(s"a phase-2-invalid transaction that proposes $version is accepted") {
            assert(failures(isValid = false, params.govActionDeposit)(proposal(version)) == Nil)
        }

        test(s"a valid transaction that proposes $version fails the governance rule") {
            assert(
              failures(isValid = true, params.govActionDeposit)(proposal(version)) ==
                  Seq("ProposalCantFollow")
            )
        }
    }
}
