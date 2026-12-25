package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.Network
import scalus.cardano.ledger.*
import scalus.cardano.node.emulator.ChainConfig
import scalus.cardano.txbuilder.TxBuilder
import scalus.testing.kit.Party.Alice
import scalus.uplc.builtin.ByteString

/** The builder makes, and the ledger rules accept, transactions with the metadata that only the
  * widest forms of [[Metadatum]] hold.
  */
class MetadataAcceptedTest extends AnyFunSuite {

    private given env: CardanoInfo = CardanoInfo.mainnet
    private val alice = Alice.address(Network.Mainnet)
    private val input = Input(TransactionHash.fromByteString(ByteString.fromHex("0" * 64)), 0)

    private def assertAccepted(metadatum: Metadatum): Unit = {
        val utxos: Utxos = Map(input -> Output(alice, Value.ada(1000)))
        val emulator = Emulator.withState(
          EmulatorInitialState.empty.withUtxos(utxos),
          rules.Context.testMainnet(),
          ChainConfig.instant
        )
        val built = TxBuilder(env)
            .spend(Utxo(input, utxos(input)))
            .metadata(AuxiliaryData.Metadata(Map(Word64(0) -> metadatum)))
            .complete(utxos, alice)
            .transaction
        // as a node reads it
        given ProtocolVersion = env.protocolParams.protocolVersion
        val transaction = Transaction.fromCbor(Alice.signer.sign(built).toCbor)
        assert(transaction.auxiliaryData.get.value.getMetadata == Map(Word64(0) -> metadatum))
        assert(emulator.ledgerFailures(transaction).isEmpty)
        assert(emulator.submitSync(transaction).isRight)
    }

    test("integers outside the range of a Long") {
        val two63 = BigInt(1) << 63
        for value <- Seq(two63, two63 * 2 - 1, -two63 - 1, -two63 * 2) do
            assertAccepted(Metadatum.integer(value))
    }

    test("lists and maps nested 15,900 levels deep, as deep as a transaction holds") {
        val zero: Metadatum = Metadatum.Int(0)
        assertAccepted((1 to 15_900).foldLeft(zero)((held, _) => Metadatum.List(Vector(held))))
        assertAccepted((1 to 7_900).foldLeft(zero)((held, _) => Metadatum.Map(Map(zero -> held))))
        assertAccepted((1 to 7_900).foldLeft(zero)((held, _) => Metadatum.Map(Map(held -> zero))))
    }
}
