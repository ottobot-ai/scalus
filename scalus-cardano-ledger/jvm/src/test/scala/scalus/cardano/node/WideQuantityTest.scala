package scalus.cardano.node

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.ledger.*
import scalus.cardano.txbuilder.TxBuilder
import scalus.json.Json
import scalus.testing.kit.Party.{Alice, Bob}
import scalus.utils.await

/** Outputs that hold 2^63 tokens or more, up to 2^64 - 1, through the builder, the emulator, the
  * script context and the JSON of the providers.
  */
class WideQuantityTest extends AnyFunSuite {
    private given env: CardanoInfo = CardanoInfo.mainnet

    private val policy: PolicyId = ScriptHash.fromHex("ab" * 28)
    private val name = AssetName.fromString("token")
    private val genesisHash = TransactionHash.fromHex("00" * 32)
    private val max = BigInt(2).pow(64) - 1
    private def value(ada: Long, tokens: BigInt): Value =
        Value.asset(policy, name, tokens, Coin.ada(ada))

    private def emulator(values: Value*): Emulator = Emulator(
      initialUtxos = values.zipWithIndex
          .map((v, i) => Input(genesisHash, i) -> Output(Alice.address, v))
          .toMap
    )

    /** The tokens of each output of `tx`, read back from its bytes. */
    private def tokens(tx: Transaction): Seq[BigInt] =
        Transaction
            .fromCbor(tx.toCbor)(using ProtocolVersion.vanRossemPV)
            .body
            .value
            .outputs
            .map(_.value.value.asset(policy, name))

    private def pay(provider: Emulator, outputs: Value*): Transaction =
        outputs
            .foldLeft(TxBuilder(env))((builder, v) => builder.payTo(Bob.address, v))
            .complete(provider, Alice.address)
            .await()
            .sign(Alice.signer)
            .transaction

    test("a payment out of 2^64 - 1 tokens is built and accepted, with the change") {
        val provider = emulator(value(100, max))
        val tx = pay(provider, value(5, 7))
        assert(tokens(tx) == Seq(BigInt(7), max - 7))
        assert(provider.submitSync(tx).isRight)
    }

    test("two outputs of 2^63 - 1 tokens are selected and merged into one") {
        val provider = emulator(value(50, Long.MaxValue), value(50, Long.MaxValue))
        val tx = pay(provider, value(5, max - 1))
        assert(tx.body.value.inputs.toSeq.size == 2)
        assert(tokens(tx).sum == max - 1)
        assert(provider.submitSync(tx).isRight)
    }

    test("the emulator refuses a transaction that creates 2^64 tokens") {
        val provider = emulator(value(100, 5))
        val fee = Coin.ada(1)
        val tx = Alice.signer.sign(
          Transaction(
            TransactionBody(
              inputs = TaggedSortedSet(Input(genesisHash, 0)),
              outputs = IndexedSeq(value(50, max), value(49, 6))
                  .map(v => Sized(Output(Alice.address, v))),
              fee = fee
            )
          )
        )
        provider.submitSync(tx) match
            case Left(error) => assert(error.rule == "ValueNotConserved", error)
            case Right(_)    => fail("a transaction creating 2^64 tokens was applied")
    }

    test("the script context holds the exact quantity") {
        val onchain = LedgerToPlutusTranslation.getValue(value(5, max))
        assert(onchain.quantityOf(policy, name.bytes) == max)
        assert(onchain.toLedgerValue == value(5, max))
    }

    test("the providers read a quantity of 2^64 - 1") {
        val address = Alice.address.toBech32.get
        val txId = "11" * 32
        val asset = policy.toHex + name.bytes.toHex

        def blockfrost(quantity: ujson.Value) = BlockfrostProvider.parseUtxos(
          ujson.write(
            ujson.Arr(
              ujson.Obj(
                "tx_hash" -> txId,
                "output_index" -> 0,
                "address" -> address,
                "amount" -> ujson.Arr(
                  ujson.Obj("unit" -> "lovelace", "quantity" -> "5000000"),
                  ujson.Obj("unit" -> asset, "quantity" -> quantity)
                )
              )
            )
          )
        )
        assert(blockfrost(max.toString).values.head.value == value(5, max))
        // a JSON number is a `Double` here, which cannot hold it
        assertThrows[IllegalArgumentException](blockfrost(max.toDouble))

        val ogmios = OgmiosJson.readUtxos(
          Json.read(
            s"""[{"transaction": {"id": "$txId"}, "index": 0, "address": "$address",
               |  "value": {"ada": {"lovelace": 5000000},
               |            "${policy.toHex}": {"${name.bytes.toHex}": $max}}}]""".stripMargin
          )
        )
        assert(ogmios.values.head.value == value(5, max))
        assert(NodeServices.readQuantity(Json.read(max.toString)) == max)
        for bad <- Seq("1.5", "-1", (max + 1).toString) do
            assertThrows[ArithmeticException](NodeServices.readQuantity(Json.read(bad)))
    }
}
