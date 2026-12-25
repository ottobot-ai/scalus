package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.{Address, Network}
import scalus.cardano.ledger.*
import scalus.cardano.ledger.utils.TxBalance
import scalus.cardano.node.emulator.ChainConfig
import scalus.cardano.txbuilder.{TransactionBuilder, TxBuilder}
import scalus.testing.kit.Party.*
import scalus.uplc.builtin.{ByteString, Data}
import scalus.uplc.{PlutusV3, Term}

/** The balance of a transaction whose certificates or proposals state another deposit or refund
  * than the ledger holds.
  *
  * Only the certificate and governance rules check a stated amount, and they do not run for a
  * phase-2-invalid transaction (`conwayLedgerTransitionTRC`,
  * eras/conway/impl/src/Cardano/Ledger/Conway/Rules/ Ledger.hs), while the balance is always
  * checked.
  */
class StatedDepositTest extends AnyFunSuite {

    private given env: CardanoInfo = CardanoInfo.mainnet
    private val params = env.protocolParams
    private val keyDeposit = params.stakeAddressDeposit
    private val dRepDeposit = params.dRepDeposit

    private val genesis = TransactionHash.fromByteString(ByteString.fromHex("0" * 64))
    private val alice = Alice.address(Network.Mainnet)
    private val scriptInput = Input(genesis, 10)

    private val alwaysOk: Script.PlutusV3 = PlutusV3.alwaysOk.script
    private val alwaysFails: Script.PlutusV3 = Script.PlutusV3(Term.Error().plutusV3.cborByteString)

    /** Alice's key: no account and no DRep holds it at the start. */
    private val fresh = Credential.KeyHash(Alice.addrKeyHash)

    /** Bob's key: an account and a DRep hold it. */
    private val held = Credential.KeyHash(Bob.addrKeyHash)
    private val heldDRepDeposit = dRepDeposit - 7_000_000

    /** A state in which the account of [[held]] has another deposit than a new one pays. */
    private val heldKeyDeposit = keyDeposit + 1_000_000
    private val state = CertState.empty.copy(
      vstate = VotingState.empty
          .copy(dreps = Map(held -> DRepState(expiry = 0, None, Coin(heldDRepDeposit), Set.empty))),
      dstate = DelegationState(
        Map(held -> ConwayAccountState(Coin.zero, Coin(heldKeyDeposit), None, None))
      )
    )

    private val pool = PoolKeyHash.fromByteString(Charles.addrKeyHash)

    /** An emulator with Alice's UTxOs and one UTxO locked by `script`. */
    private def emulator(script: Script): Emulator = {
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

    /** The names of the failures of a transaction that spends the script UTxO, changes its body
      * with `change`, and takes `deposits` lovelace, less if negative, from Alice's change output.
      */
    private def failures(
        isValid: Boolean,
        deposits: Long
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
                val rest = Value(out.value.coin - Coin(extraFee + deposits), out.value.assets)
                change(
                  body.copy(
                    fee = body.fee + Coin(extraFee),
                    outputs = body.outputs.updated(index, Sized(Output(out.address, rest)))
                  )
                )
            }
            .copy(isValid = isValid)
        val signed = Bob.signer.sign(Alice.signer.sign(tx))
        e.ledgerFailures(signed).flatMap(TransactionException.ledgerNames)
    }

    private def certificates(certs: Seq[Certificate])(body: TransactionBody): TransactionBody =
        body.copy(certificates = TaggedOrderedStrictSet.from(certs))

    /** @param certificate
      *   the certificate, with the amount it states
      * @param counted
      *   the deposit, or the refund if negative, that the ledger counts for a stated amount
      * @param failure
      *   the failure of the certificate rules for a wrong amount
      */
    private case class Kind(
        name: String,
        certificate: Coin => Certificate,
        right: Long,
        counted: Long => Long,
        failure: String
    )

    private def registration(name: String, certificate: Coin => Certificate) =
        Kind(name, certificate, keyDeposit, _ => keyDeposit, "DepositIncorrectDELEG")

    private val kinds = Seq(
      registration("a key registration", c => Certificate.RegCert(fresh, Some(c))),
      registration(
        "a key registration with a stake delegation",
        Certificate.StakeRegDelegCert(fresh, pool, _)
      ),
      registration(
        "a key registration with a vote delegation",
        Certificate.VoteRegDelegCert(fresh, DRep.AlwaysAbstain, _)
      ),
      registration(
        "a key registration with both delegations",
        Certificate.StakeVoteRegDelegCert(fresh, pool, DRep.AlwaysAbstain, _)
      ),
      Kind(
        "a key deregistration",
        c => Certificate.UnregCert(held, Some(c)),
        keyDeposit,
        _ => -keyDeposit,
        "RefundIncorrectDELEG"
      ),
      Kind(
        "a DRep registration",
        Certificate.RegDRepCert(fresh, _, None),
        dRepDeposit,
        _ => dRepDeposit,
        "ConwayDRepIncorrectDeposit"
      ),
      // the refund is the one amount that the ledger takes from the certificate
      Kind(
        "a DRep deregistration",
        Certificate.UnregDRepCert(held, _),
        heldDRepDeposit,
        -_,
        "ConwayDRepIncorrectRefund"
      )
    )

    for
        kind <- kinds
        (wrong, difference) <- Seq("too much" -> 1_500_000L, "too little" -> -1_500_000L)
    do {
        val stated = kind.right + difference
        val change = certificates(Seq(kind.certificate(Coin(stated))))
        val counted = kind.counted(stated)
        // what the transaction pays if the other of the two amounts counts
        val other =
            if counted.abs == stated then counted.sign * kind.right else counted.sign * stated

        test(s"${kind.name} that states $wrong: a phase-2-invalid transaction is accepted") {
            assert(failures(isValid = false, counted)(change) == Nil)
        }

        test(s"${kind.name} that states $wrong: the other balance is refused") {
            assert(failures(isValid = false, other)(change) == Seq("ValueNotConservedUTxO"))
        }

        test(s"${kind.name} that states $wrong, in a valid transaction") {
            val found = failures(isValid = true, counted)(change)
            assert(found.contains(kind.failure), found)
            assert(!found.contains("ValueNotConservedUTxO"), found)
            assert(failures(isValid = true, other)(change).contains("ValueNotConservedUTxO"))
        }
    }

    test("the deposits and refunds of several certificates of one credential") {
        val some = Some(Coin(5))
        def register(credential: Credential) = Certificate.RegCert(credential, some)
        def deregister(credential: Credential) = Certificate.UnregCert(credential, some)
        val cases = Seq[(String, Seq[Certificate], Long)](
          ("registered, then deregistered", Seq(register(fresh), deregister(fresh)), 0),
          ("deregistered, then registered", Seq(deregister(fresh), register(fresh)), keyDeposit),
          ("a held one deregistered", Seq(deregister(held)), -heldKeyDeposit),
          (
            "a held one registered, then deregistered",
            Seq(register(held), deregister(held)),
            0
          ),
          (
            "a held one deregistered, then registered",
            Seq(deregister(held), register(held)),
            keyDeposit - heldKeyDeposit
          ),
          (
            "a held one deregistered twice",
            Seq(deregister(held), Certificate.UnregCert(held, None)),
            -2 * heldKeyDeposit
          ),
          (
            "registered twice",
            Seq(register(fresh), Certificate.RegCert(fresh, None)),
            2 * keyDeposit
          ),
          ("deregistered, but not registered", Seq(deregister(fresh)), 0),
          (
            "a DRep registered, then deregistered",
            Seq(
              Certificate.RegDRepCert(fresh, Coin(5), None),
              Certificate.UnregDRepCert(fresh, Coin(7))
            ),
            dRepDeposit - 7
          )
        )
        for (name, certs, deposits) <- cases do assert(paid(certs, params) == deposits, name)
    }

    /** What the certificates pay in deposits, minus what they refund, against [[state]]. */
    private def paid(certs: Seq[Certificate], params: ProtocolParams): Long = {
        val body = TransactionBody(TaggedSortedSet.empty, IndexedSeq.empty, Coin.zero)
        val tx = Transaction(certificates(certs)(body))
        val consumed = TxBalance.consumed(tx, state, Map.empty, params).fold(throw _, _.coin.value)
        TxBalance.produced(tx, state, params).coin.value - consumed
    }

    test("from protocol version 12 a key deregistration refunds the amount it states") {
        val dijkstra = params.copy(protocolVersion = ProtocolVersion(12, 0))
        val stated = Some(Coin(5))
        def paidAt12(certs: Certificate*) = paid(certs, dijkstra)
        assert(paidAt12(Certificate.UnregCert(held, stated)) == -5)
        assert(paidAt12(Certificate.UnregCert(fresh, stated)) == -5)
        assert(paidAt12(Certificate.RegCert(fresh, stated)) == keyDeposit)
        assert(
          paidAt12(Certificate.RegCert(fresh, stated), Certificate.UnregCert(fresh, stated)) ==
              keyDeposit - 5
        )
        assert(paidAt12(Certificate.RegDRepCert(fresh, Coin(5), None)) == dRepDeposit)
        assert(paidAt12(Certificate.UnregDRepCert(held, Coin(5))) == -5)
    }

    test("the builder balances deregistrations by the held deposit, or the stated one without it") {
        def change(state: CertState, certs: Certificate*) = {
            val input = Input(genesis, 0)
            val tx = Transaction(
              certificates(certs)(
                TransactionBody(TaggedSortedSet(input), IndexedSeq.empty, Coin.zero)
              )
            )
            val utxos: Utxos = Map(input -> Output(alice, Value.ada(1000)))
            TransactionBuilder.calculateChangeValue(tx, utxos, params, state).coin.value -
                Value.ada(1000).coin.value
        }
        val deregistration = Certificate.UnregCert(held, Some(Coin(heldKeyDeposit)))
        val dRep = Certificate.UnregDRepCert(held, Coin(heldDRepDeposit))
        for state <- Seq(state, CertState.empty) do
            assert(change(state, deregistration) == heldKeyDeposit)
            assert(change(state, dRep) == heldDRepDeposit)
            // the second one refunds the deposit of the registration
            assert(
              change(
                state,
                deregistration,
                Certificate.RegCert(held, Some(Coin(keyDeposit))),
                Certificate.UnregCert(held, Some(Coin(keyDeposit)))
              ) == heldKeyDeposit
            )
    }

    // ------------------------------------------------------------------ proposals

    private val proposalDeposit = params.govActionDeposit

    /** Proposals that state these deposits, each with its own anchor. */
    private def proposals(stated: Long*)(body: TransactionBody): TransactionBody =
        body.copy(proposalProcedures = TaggedOrderedSet.from(stated.zipWithIndex.map {
            (deposit, index) =>
                ProposalProcedure(
                  deposit = Coin(deposit),
                  rewardAccount = RewardAccount(Bob.account.stakeAddress(Network.Mainnet)),
                  govAction = GovAction.InfoAction,
                  anchor = Anchor(s"https://example.org/$index", DataHash.fromHex("00" * 32))
                )
        }))

    for (name, stated) <- Seq(
          "a proposal that states too much" -> Seq(proposalDeposit + 1_500_000),
          "a proposal that states too little" -> Seq(proposalDeposit - 1_500_000),
          "two proposals, one that states too much" ->
              Seq(proposalDeposit, proposalDeposit + 1_500_000),
          "two proposals that state too little" ->
              Seq(proposalDeposit - 1_500_000, proposalDeposit - 2_500_000)
        )
    do {
        val counted = stated.size * proposalDeposit

        test(s"$name: a phase-2-invalid transaction is accepted") {
            assert(failures(isValid = false, counted)(proposals(stated*)) == Nil)
        }

        test(s"$name: the other balance is refused") {
            assert(
              failures(isValid = false, stated.sum)(proposals(stated*)) ==
                  Seq("ValueNotConservedUTxO")
            )
        }

        test(s"$name, in a valid transaction") {
            val found = failures(isValid = true, counted)(proposals(stated*))
            assert(found.contains("ProposalDepositIncorrect"), found)
            assert(!found.contains("ValueNotConservedUTxO"), found)
        }
    }

    test("the builder balances a proposal by the current deposit, at protocol version 12 too") {
        val input = Input(genesis, 0)
        val utxos: Utxos = Map(input -> Output(alice, Value.ada(1_000_000)))
        val body = TransactionBody(TaggedSortedSet(input), IndexedSeq.empty, Coin.zero)
        for
            version <- Seq(params.protocolVersion, ProtocolVersion(12, 0))
            stated <- Seq(Seq(proposalDeposit), Seq(5L), Seq(5L, proposalDeposit + 5))
        do
            val change = TransactionBuilder.calculateChangeValue(
              Transaction(proposals(stated*)(body)),
              utxos,
              params.copy(protocolVersion = version)
            )
            assert(change == Value.ada(1_000_000) - Value.lovelace(stated.size * proposalDeposit))
    }
}
