package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.{Address, Network, StakeAddress, StakePayload}
import scalus.cardano.ledger.*
import scalus.cardano.ledger.TransactionWitnessSet.given
import scalus.cardano.ledger.utils.TxBalance
import scalus.cardano.node.emulator.ChainConfig
import scalus.cardano.txbuilder.{TransactionBuilder, TxBuilder}
import scalus.testing.kit.Party.*
import scalus.uplc.builtin.{ByteString, Data}
import scalus.uplc.{PlutusV3, Term}

/** Transactions through the emulator whose certificates, proposals or amounts a test sets itself,
  * and whose balance it states. Each is read back from its bytes first.
  */
abstract class BalancedTransactionTest extends AnyFunSuite {

    protected given env: CardanoInfo = CardanoInfo.mainnet
    protected val params = env.protocolParams
    protected val keyDeposit = params.stakeAddressDeposit.value
    protected val dRepDeposit = params.dRepDeposit.value

    protected val genesis = TransactionHash.fromByteString(ByteString.fromHex("0" * 64))
    protected val alice = Alice.address(Network.Mainnet)
    protected val scriptInput = Input(genesis, 10)

    protected val alwaysOk: Script.PlutusV3 = PlutusV3.alwaysOk.script
    protected val alwaysFails: Script.PlutusV3 =
        Script.PlutusV3(Term.Error().plutusV3.cborByteString)

    /** Alice's key: no account and no DRep holds it at the start. */
    protected val fresh = Credential.KeyHash(Alice.addrKeyHash)

    /** Bob's key: an account and a DRep hold it. */
    protected val held = Credential.KeyHash(Bob.addrKeyHash)
    protected val heldDRepDeposit = dRepDeposit - 7_000_000

    /** A state in which the account of [[held]] has another deposit than a new one pays. */
    protected val heldKeyDeposit = keyDeposit + 1_000_000
    protected val state = CertState.empty.copy(
      vstate = VotingState.empty
          .copy(dreps = Map(held -> DRepState(expiry = 0, None, Coin(heldDRepDeposit), Set.empty))),
      dstate = DelegationState(
        Map(held -> ConwayAccountState(Coin.zero, Coin(heldKeyDeposit), None, None))
      )
    )

    protected val pool = PoolKeyHash.fromByteString(Charles.addrKeyHash)

    /** An emulator with Alice's UTxOs and one UTxO locked by `script`. */
    protected def emulator(script: Script): Emulator = {
        val utxos: Utxos =
            (0 until 10).map(i => Input(genesis, i) -> Output(alice, Value.ada(300_000))).toMap +
                (scriptInput -> Output(
                  Address(Network.Mainnet, Credential.ScriptHash(script.scriptHash)),
                  Value.ada(10),
                  DatumOption.Inline(Data.unit)
                ))
        Emulator.withState(
          EmulatorInitialState.empty
              .withUtxos(utxos)
              .withStakeRegistrations(Seq(EmulatorStakeRegistration(held)))
              .withDRepRegistrations(
                Seq(EmulatorDRepRegistration(held, Coin(heldDRepDeposit)))
              ),
          rules.Context.testMainnet(),
          ChainConfig.instant
        )
    }

    protected def failures(isValid: Boolean, deposits: Long)(
        change: TransactionBody => TransactionBody
    ): Seq[String] = failures(isValid, Coin(deposits))(change)

    /** The names of the failures of a transaction that spends the script UTxO, changes its body
      * with `change`, and takes `deposits`, adding it if negative, from Alice's change output. Its
      * witnesses hold `nativeScripts` too.
      */
    protected def failures(
        isValid: Boolean,
        deposits: Coin,
        nativeScripts: Seq[Script.Native] = Nil
    )(change: TransactionBody => TransactionBody): Seq[String] = {
        val script = if isValid then alwaysOk else alwaysFails
        val e = emulator(script)
        val extraFee = 100_000L
        val spending = TxBuilder(env, PlutusScriptEvaluator.const(ExUnits(100_000, 50_000_000)))
            .spend(Utxo(scriptInput, e.utxos(scriptInput)), Data.unit, script)
            .spend(Utxo(Input(genesis, 0), e.utxos(Input(genesis, 0))))
            .complete(e.utxos.filter(_._2.address == alice), alice)
            .transaction
        val tx = spending
            .withBody { body =>
                val index = body.outputs.lastIndexWhere(_.value.address == alice)
                val out = body.outputs(index).value
                val rest = Value(out.value.coin - Coin(extraFee) - deposits, out.value.assets)
                change(
                  body.copy(
                    fee = body.fee + Coin(extraFee),
                    outputs = body.outputs.updated(index, Sized(Output(out.address, rest)))
                  )
                )
            }
            .copy(isValid = isValid)
            .withWitness(w => w.copy(nativeScripts = TaggedSortedMap(nativeScripts*)))
        val signed = Bob.signer.sign(Alice.signer.sign(tx))
        val received = Transaction.fromCbor(signed.toCbor)(using params.protocolVersion)
        e.ledgerFailures(received).flatMap(TransactionException.ledgerNames)
    }

    protected def certificates(certs: Seq[Certificate])(body: TransactionBody): TransactionBody =
        body.copy(certificates = TaggedOrderedStrictSet.from(certs))

    /** A reward account that is registered from the start */
    protected val account = RewardAccount(
      StakeAddress(
        Network.Mainnet,
        StakePayload.Stake(StakeKeyHash.fromByteString(Bob.addrKeyHash))
      )
    )

    /** The body with a proposal of `action` that states `deposit` */
    protected def proposal(deposit: Coin, action: GovAction)(body: TransactionBody) =
        body.copy(proposalProcedures =
            TaggedOrderedSet.from(
              Seq(
                ProposalProcedure(
                  deposit,
                  account,
                  action,
                  Anchor("https://example.org", DataHash.fromHex("00" * 32))
                )
              )
            )
        )
}
