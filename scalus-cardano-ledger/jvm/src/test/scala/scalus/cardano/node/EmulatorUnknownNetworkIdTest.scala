package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.{Network, StakeAddress, StakePayload}
import scalus.cardano.ledger.*
import scalus.cardano.txbuilder.TransactionBuilderStep.{IssueCertificate, SubmitProposal}
import scalus.cardano.txbuilder.{PubKeyWitness, ScriptSource, TransactionBuilderStep, TwoArgumentPlutusScriptWitness, TxBuilder}
import scalus.testing.kit.Party.Alice
import scalus.testing.kit.TestUtil.genesisHash
import scalus.uplc.builtin.Data

import scala.util.{Failure, Success, Try}

/** A funded and signed transaction with a failing script and `isValid` false, which names a reward
  * account with an unknown network id.
  *
  * The ledger refuses it while decoding (`decodeAccountAddressT`, cardano-ledger-core Address.hs).
  * No later rule can: LEDGER runs CERTS and GOV, which compare the network, only when `isValid` is
  * true.
  */
class EmulatorUnknownNetworkIdTest extends AnyFunSuite {

    private val env = CardanoInfo.mainnet
    private val alice = Alice.address(Network.Mainnet)

    private val failingScript: Script.PlutusV3 = {
        import scalus.compiler.compile
        import scalus.toUplc
        val program = compile((_: Data) => scalus.cardano.onchain.plutus.prelude.fail())
            .toUplc(true)
            .plutusV3
        Script.PlutusV3(program.cborByteString)
    }

    private def account(network: Network) =
        RewardAccount(StakeAddress(network, StakePayload.Stake(Alice.account.stakeKeyHash)))

    /** Decodes and submits the bytes of a transaction with `step` and `isValid` false. */
    private def submit(step: TransactionBuilderStep): Try[Either[SubmitError, TransactionHash]] = {
        val emulator = Emulator.withRegisteredStakeCredentials(
          initialUtxos = Map(Input(genesisHash, 0) -> Output(alice, Value.ada(500_000))),
          initialStakeRewards = Map(Credential.ScriptHash(failingScript.scriptHash) -> Coin.ada(7))
        )
        // The constant evaluator does not run the failing script, so the builder completes
        val bytes = TxBuilder
            .withConstMaxBudgetEvaluator(env)
            .withdrawRewards(
              StakeAddress(Network.Mainnet, StakePayload.Script(failingScript.scriptHash)),
              Coin.ada(7),
              TwoArgumentPlutusScriptWitness(
                ScriptSource.PlutusScriptValue(failingScript),
                Data.unit
              )
            )
            .addSteps(step)
            .complete(emulator.utxos, alice)
            .sign(Alice.signer)
            .transaction
            .copy(isValid = false)
            .toCbor
        given ProtocolVersion = env.protocolParams.protocolVersion
        Try(Transaction.fromCbor(bytes)).map(emulator.submitSync)
    }

    private def check(step: RewardAccount => TransactionBuilderStep): Unit = {
        val control = submit(step(account(Network.Mainnet)))
        assert(control.toOption.exists(_.isRight), control)
        for networkId <- Seq[Byte](2, 15) do
            submit(step(account(Network.Other(networkId)))) match
                case Failure(error) =>
                    val messages = Iterator
                        .iterate(error)(_.getCause)
                        .takeWhile(_ != null)
                        .map(e => String.valueOf(e.getMessage))
                        .toSeq
                    assert(
                      messages.exists(_.contains(s"Unknown network id $networkId")),
                      messages
                    )
                case Success(answer) => fail(s"it decodes, and the emulator answers $answer")
    }

    test("the reward account of a pool with an unknown network id is refused") {
        check(rewardAccount =>
            IssueCertificate(
              Certificate.PoolRegistration(
                operator = Alice.addrKeyHash,
                vrfKeyHash = VrfKeyHash.fromHex("a" * 64),
                pledge = Coin.ada(100),
                cost = Coin(env.protocolParams.minPoolCost),
                margin = UnitInterval(1, 10),
                rewardAccount = rewardAccount,
                poolOwners = Set(Alice.addrKeyHash),
                relays = IndexedSeq.empty,
                poolMetadata = None
              ),
              PubKeyWitness
            )
        )
    }

    test("the return account of a proposal with an unknown network id is refused") {
        check(rewardAccount =>
            SubmitProposal(
              ProposalProcedure(
                Coin(env.protocolParams.govActionDeposit),
                rewardAccount,
                GovAction.InfoAction,
                Anchor("https://example.com", DataHash.fromHex("00" * 32))
              )
            )
        )
    }
}
