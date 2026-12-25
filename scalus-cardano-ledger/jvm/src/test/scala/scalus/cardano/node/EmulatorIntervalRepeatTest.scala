package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.*
import scalus.cardano.txbuilder.TransactionBuilderStep.{IssueCertificate, SubmitProposal}
import scalus.cardano.txbuilder.{PubKeyWitness, TxBuilder}
import scalus.testing.kit.Party.Alice
import scalus.uplc.builtin.{platform, ByteString}

import scala.util.{Failure, Success, Try}

/** A funded and signed transaction with two certificates, or two proposals, that differ only in the
  * terms of a fraction. The ledger refuses it while decoding: `decodeOSet` (cardano-data
  * Data/OSet/Strict.hs) counts the two as one, as its fractions are in lowest terms.
  */
class EmulatorIntervalRepeatTest extends AnyFunSuite {

    private val first = UnitInterval(1, 10)
    private val placeholder = UnitInterval(3, 11)

    /** The CBOR of an interval with terms below 24, always six bytes. */
    private def hex(i: UnitInterval) = f"d81e82${i.numerator}%02x${i.denominator}%02x"

    /** The bytes of the tx that `build` makes, with `second` written over `placeholder` in its body
      * and signed after that: the builder merges a repeat.
      */
    private def signedTx(
        imp: GovImp,
        second: UnitInterval,
        build: TxBuilder => TxBuilder
    ): Array[Byte] = {
        val alice = Alice.address(imp.env.network)
        val utxos = imp.e.utxos.filter((_, out) => out.address == alice)
        val built = build(TxBuilder(imp.env)).complete(utxos, alice).transaction
        val before = ByteString.fromArray(built.body.raw).toHex
        assert(before.contains(hex(first)))
        assert(before.split(hex(placeholder), -1).length == 2)
        val body = before.replace(hex(placeholder), hex(second))
        val id = platform.blake2b_256(ByteString.fromHex(body))
        val key = Alice.account.paymentKeyPair
        val witness = s"825820${key.verificationKey.toHex}5840${key.sign(id).toHex}"
        ByteString.fromHex(s"84${body}a10081${witness}f5f6").bytes
    }

    private def check(build: GovImp => TxBuilder => TxBuilder): Unit = {
        given ProtocolVersion = CardanoInfo.mainnet.protocolParams.protocolVersion

        // the control: the same tx is accepted when the second fraction has another value
        val control = new GovImp()
        val other = Transaction.fromCbor(signedTx(control, UnitInterval(3, 20), build(control)))
        val accepted = control.e.submitSync(other)
        assert(accepted == Right(other.id))

        val imp = new GovImp()
        Try(Transaction.fromCbor(signedTx(imp, UnitInterval(2, 20), build(imp)))) match
            case Failure(error) =>
                val messages = Iterator
                    .iterate[Throwable](error)(_.getCause)
                    .takeWhile(_ != null)
                    .map(e => String.valueOf(e.getMessage))
                    .toSeq
                assert(messages.exists(_.contains("does not match the total count")), messages)
            case Success(tx) =>
                val answer = imp.e.submitSync(tx)
                fail(
                  s"it decodes; the emulator answers $answer and holds " +
                      s"${imp.e.govState.proposals.size} proposals and the pools " +
                      imp.e.certState.pstate.stakePools.keySet.map(_.toHex)
                )
    }

    test("two pool registrations with the margins 1/10 and 2/20 are refused") {
        def registration(margin: UnitInterval) = Certificate.PoolRegistration(
          operator = Alice.addrKeyHash,
          vrfKeyHash = VrfKeyHash.fromHex("a" * 64),
          pledge = Coin.ada(100),
          cost = Coin(CardanoInfo.mainnet.protocolParams.minPoolCost),
          margin = margin,
          rewardAccount = RewardAccount(GovImp.stakeAddress(Alice)),
          poolOwners = Set(Alice.addrKeyHash),
          relays = IndexedSeq.empty,
          poolMetadata = None
        )
        check { _ => builder =>
            builder.addSteps(
              IssueCertificate(registration(first), PubKeyWitness),
              IssueCertificate(registration(placeholder), PubKeyWitness)
            )
        }
    }

    test("two committee proposals with the thresholds 1/10 and 2/20 are refused") {
        check { imp =>
            def proposal(threshold: UnitInterval) = ProposalProcedure(
              Coin(imp.params.govActionDeposit),
              RewardAccount(GovImp.stakeAddress(Alice)),
              GovAction.UpdateCommittee(None, Set.empty, Map.empty, threshold),
              Anchor("https://example.com", DataHash.fromHex("00" * 32))
            )
            _.addSteps(SubmitProposal(proposal(first)), SubmitProposal(proposal(placeholder)))
        }
    }
}
