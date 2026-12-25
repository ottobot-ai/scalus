package scalus.cardano.node

import scalus.cardano.address.{Address, Network}
import scalus.cardano.ledger.*
import scalus.cardano.node.emulator.ChainConfig
import scalus.cardano.txbuilder.{NativeScriptWitness, TxBuilder}
import scalus.testing.kit.Party.{Alice, Bob}
import scalus.uplc.test.SmallStack

/** Only the size of a transaction bounds how deep a native script nests (`TimelockRaw`,
  * eras/allegra/impl/src/Cardano/Ledger/Allegra/Scripts.hs, decodes a list of scripts with no
  * limit). Each test has the deepest script that a transaction holds, about 5,300 levels in 16,384
  * bytes, and runs on a small stack from the bytes to the verdict.
  */
class NativeScriptNestingTest extends BalancedTransactionTest {

    private val byAlice = Timelock.Signature(AddrKeyHash.fromByteString(Alice.addrKeyHash))
    private val byBob = Timelock.Signature(AddrKeyHash.fromByteString(Bob.addrKeyHash))
    private val maxSize = params.maxTxSize.toInt
    private val funds = Input(genesis, 0)

    private def nested(levels: Int, leaf: Timelock) = Script.Native(
      (1 to levels).foldLeft(leaf)((held, _) => Timelock.AllOf(IndexedSeq(held)))
    )

    private def address(script: Script.Native) =
        Address(Network.Mainnet, Credential.ScriptHash(script.scriptHash))

    private def withUtxos(utxos: (Input, TransactionOutput)*): Emulator = Emulator.withState(
      EmulatorInitialState.empty.withUtxos(
        utxos.toMap + (funds -> Output(alice, Value.ada(1000)))
      ),
      rules.Context.testMainnet(),
      ChainConfig.instant
    )

    private def signed(e: Emulator)(build: TxBuilder => TxBuilder): Array[Byte] = {
        val change = Map(funds -> e.utxos(funds))
        val start = TxBuilder(env).spend(Utxo(funds, e.utxos(funds)))
        Alice.signer.sign(build(start).complete(change, alice).transaction).toCbor
    }

    /** The levels of the deepest script with which the bytes of `transaction` fit. */
    private def deepest(transaction: Script.Native => Array[Byte]): Int = {
        val some = 1000
        val levels = some + (maxSize - transaction(nested(some, byAlice)).length) / 3
        assert(levels > 5000)
        val size = transaction(nested(levels, byAlice)).length
        assert(size > maxSize - 3 && size <= maxSize)
        levels
    }

    /** The names of the failures; none only if the emulator takes the transaction. */
    private def verdict(e: Emulator, bytes: Array[Byte]): Seq[String] = SmallStack.run {
        val received = Transaction.fromCbor(bytes)(using params.protocolVersion)
        assert(received.toString.nonEmpty)
        val names = e.ledgerFailures(received).flatMap(TransactionException.ledgerNames)
        val submitted = e.submitSync(received)
        assert(submitted.isRight == names.isEmpty, submitted.toString.take(1000))
        names
    }

    private val notValidating = Seq("ScriptWitnessNotValidatingUTXOW")
    private val locked = Input(genesis, 1)

    private def spending(script: Script.Native): (Emulator, Array[Byte]) = {
        val e = withUtxos(locked -> Output(address(script), Value.ada(10)))
        val witness = NativeScriptWitness.attached(script)
        e -> signed(e)(_.spend(Utxo(locked, e.utxos(locked)), witness))
    }

    test("a deep script in the witness set") {
        val levels = deepest(spending(_)._2)
        assert(verdict.tupled(spending(nested(levels, byAlice))) == Nil)
        assert(verdict.tupled(spending(nested(levels, byBob))) == notValidating)
    }

    test("a deep script in an output, and then as a reference script") {
        def publishing(e: Emulator, script: Script.Native) = signed(e)(
          _.output(Output(alice, Value.ada(100), None, Some(ScriptRef(script))))
        )
        val levels = deepest(publishing(withUtxos(), _))
        for (leaf, expected) <- Seq(byAlice -> Nil, byBob -> notValidating) do
            val script = nested(levels, leaf)
            val e = withUtxos(locked -> Output(address(script), Value.ada(10)))
            assert(verdict(e, publishing(e, script)) == Nil)
            val (published, output) = e.utxos.find(_._2.scriptRef.isDefined).get
            assert(output.scriptRef.get.script.scriptHash == script.scriptHash)

            val (change, funds) =
                e.utxos.find((_, o) => o.address == alice && o.scriptRef.isEmpty).get
            val unlocking = TxBuilder(env)
                .spend(Utxo(change, funds))
                .references(Utxo(published, output))
                .spend(Utxo(locked, e.utxos(locked)), NativeScriptWitness.reference())
                .complete(Map(change -> funds), alice)
                .transaction
            assert(verdict(e, Alice.signer.sign(unlocking).toCbor) == expected)
    }

    test("a deep script in the auxiliary data") {
        def holding(script: Script.Native) = {
            val e = withUtxos()
            val data = AuxiliaryData.AlonzoFormat(nativeScripts = IndexedSeq(script.script))
            e -> signed(e)(_.metadata(data))
        }
        val levels = deepest(holding(_)._2)
        assert(verdict.tupled(holding(nested(levels, byBob))) == Nil)
    }
}
