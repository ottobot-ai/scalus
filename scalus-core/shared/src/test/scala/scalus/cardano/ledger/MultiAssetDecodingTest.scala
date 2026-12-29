package scalus.cardano.ledger

import io.bullet.borer.Cbor
import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.ByteString

import scala.util.Try

/** The assets of an output and of a mint decode as `decodeMultiAsset` in cardano-ledger
  * (Mary/Value.hs) reads them. Below protocol version 9 it drops zero amounts and policies without
  * assets, and a repeated key keeps its last value; from 9 each of these fails; from 12 an empty
  * map of policies fails too. At every version it fails on assets too big for its compact form.
  */
class MultiAssetDecodingTest extends AnyFunSuite with TransactionBodyCbor {
    private val v8 = ProtocolVersion.valentinePV
    private val v9 = ProtocolVersion.conwayPV
    private val v11 = ProtocolVersion.vanRossemPV
    private val v12 = ProtocolVersion.dijkstraPV

    private def policy(byte: String): PolicyId = Hash(ByteString.fromHex(byte * 28))
    private def asset(name: String): AssetName = AssetName(ByteString.fromHex(name))
    private val p1 = policy("01")
    private val p2 = policy("02")
    private val a = asset("61")
    private val b = asset("62")

    private def cborMap(entries: (Item, Item)*): Item = { w =>
        w.writeMapHeader(entries.size)
        entries.foreach((k, v) => { k(w); v(w) })
    }
    private def assets(entries: (AssetName, Long)*): Item =
        cborMap(entries.map((name, amount) => value(name) -> value(amount))*)
    private def policies(entries: (PolicyId, Item)*): Item =
        cborMap(entries.map((id, assets) => value(id) -> assets)*)

    /** An enterprise address of a key hash */
    private val address = value(ByteString.fromHex("61" + "01" * 28))

    /** The assets of an output whose value is `[1000000, multiAsset]` */
    private def output(pv: ProtocolVersion, multiAsset: Item): Try[MultiAsset] = {
        val bytes =
            cbor(cborArray(address, cborArray(value(Coin(1000000)), multiAsset)))
        given OriginalCborByteArray = OriginalCborByteArray(bytes)
        given ProtocolVersion = pv
        Cbor.decode(bytes).to[TransactionOutput].valueTry.map(_.value.assets)
    }

    private def mint(pv: ProtocolVersion, multiAsset: Item): Try[MultiAsset] =
        optionalMint(pv, multiAsset).map(_.get)

    private def optionalMint(pv: ProtocolVersion, multiAsset: Item): Try[Option[MultiAsset]] =
        body(pv)(
          0 -> cborArray(),
          1 -> cborArray(),
          2 -> value(Coin(0)),
          9 -> multiAsset
        ).map(_.mint)

    private val readers = Seq(output, mint)

    /** Each malformed map, why it fails from version 9, and how it decodes below it */
    private val malformed = Seq(
      (
        policies(p1 -> assets(a -> 1L, b -> 0L)),
        "MultiAsset cannot contain zeros",
        MultiAsset.asset(p1, a, 1L)
      ),
      (
        policies(p1 -> assets(a -> 1L), p2 -> assets()),
        "Empty Assets are not allowed",
        MultiAsset.asset(p1, a, 1L)
      ),
      (
        policies(p1 -> assets(a -> 1L, a -> 2L)),
        "Repeated map key",
        MultiAsset.asset(p1, a, 2L)
      ),
      (
        policies(p1 -> assets(a -> 1L), p1 -> assets(b -> 2L)),
        "Repeated map key",
        MultiAsset.asset(p1, b, 2L)
      )
    )

    test("a zero amount, a policy without assets and a repeated key fail from version 9") {
        for
            read <- readers
            pv <- Seq(v9, v11, v12)
            (item, reason, _) <- malformed
        do assertRejected(read(pv, item), reason)
    }

    test("below version 9 they are dropped, and a repeated key keeps its last value") {
        for
            read <- readers
            (item, _, expected) <- malformed
        do assert(read(v8, item).get == expected)
    }

    test("a value with assets may be an array of indefinite length from version 12 only") {
        val coin = value(Coin(1000000))
        val held = policies(p1 -> assets(a -> 1L))
        def read(pv: ProtocolVersion, amount: Item): Seq[Try[Value]] = {
            val map = cborMap(value(0) -> address, value(1) -> amount)
            for output <- Seq(cborArray(address, amount), map) yield
                val bytes = cbor(output)
                given OriginalCborByteArray = OriginalCborByteArray(bytes)
                given ProtocolVersion = pv
                Cbor.decode(bytes).to[TransactionOutput].valueTry.map(_.value)
        }
        val expected = Value(Coin(1000000), MultiAsset.asset(p1, a, 1L))
        for result <- read(v12, indefiniteArray(coin, held)) do assert(result.get == expected)
        for pv <- Seq(v8, v9, v11); result <- read(pv, indefiniteArray(coin, held)) do
            assert(result.isFailure)
        for
            malformed <- Seq(
              indefiniteArray(coin),
              indefiniteArray(coin, held, coin),
              indefiniteArray()
            )
            result <- read(v12, malformed)
        do assert(result.isFailure)
    }

    test("an output with an empty map of policies fails from version 12 only") {
        for pv <- Seq(v8, v9, v11) do assert(output(pv, policies()).get.isEmpty)
        assertRejected(output(v12, policies()), "Empty Assets are not allowed")
    }

    test("below version 9 a mint that is empty, or has only zero amounts, decodes as no mint") {
        for item <- Seq(policies(), policies(p1 -> assets(a -> 0L))) do
            assert(optionalMint(v8, item).get.isEmpty)
            for pv <- Seq(ProtocolVersion.allegraPV, v9) do assert(optionalMint(pv, item).isFailure)
    }

    // Quantities: `decodeWord64` in an output, `decodeIntegerBounded64` in a mint

    private val max = BigInt(2).pow(64) - 1
    private def one(quantity: BigInt): Item =
        policies(p1 -> cborMap(value(a) -> (_.write(quantity.bigInteger))))

    test("an output quantity up to 2^64 - 1 decodes and encodes to the same bytes") {
        for
            pv <- Seq(v8, v9, v11, v12)
            quantity <- Seq(BigInt(1), BigInt(Long.MaxValue), BigInt(2).pow(63), max)
        do
            assert(output(pv, one(quantity)).get == MultiAsset.asset(p1, a, quantity))
            val bytes = cbor(cborArray(address, cborArray(value(Coin(1000000)), one(quantity))))
            given OriginalCborByteArray = OriginalCborByteArray(bytes)
            given ProtocolVersion = pv
            val decoded = Cbor.decode(bytes).to[TransactionOutput].value
            assert(Cbor.encode(decoded).toByteArray.sameElements(bytes))
        // the 9-byte form of an unsigned 64-bit integer
        assert(ByteString.fromArray(cbor(one(max))).toHex.endsWith("1b" + "ff" * 8))
    }

    test("an output quantity of 2^64 or below 0 fails") {
        for pv <- Seq(v8, v9, v11, v12) do
            assertRejected(output(pv, one(max + 1)), "Expected an integer as an asset quantity")
            for quantity <- Seq(BigInt(-1), BigInt(Long.MinValue), -max) do
                assertRejected(output(pv, one(quantity)), "Negative asset quantity")
    }

    test("a mint quantity is a signed 64-bit integer") {
        for pv <- Seq(v8, v9, v11, v12) do
            for quantity <- Seq(BigInt(Long.MinValue), BigInt(-1), BigInt(Long.MaxValue)) do
                val decoded = mint(pv, one(quantity)).get
                assert(decoded == MultiAsset.asset(p1, a, quantity))
                assert(Cbor.encode(Mint(decoded)).toByteArray.sameElements(cbor(one(quantity))))
            for quantity <- Seq(BigInt(2).pow(63), max, max + 1, BigInt(Long.MinValue) - 1) do
                assert(mint(pv, one(quantity)).isFailure)
    }

    test("a quantity that the ledger cannot decode does not encode") {
        def multiAsset(quantity: BigInt) = MultiAsset.asset(p1, a, quantity)
        assert(Try(Cbor.encode(Value(Coin(1), multiAsset(max))).toByteArray).isSuccess)
        assert(Try(Cbor.encode(Value(Coin(1), multiAsset(max + 1))).toByteArray).isFailure)
        assert(Try(Cbor.encode(Mint(multiAsset(BigInt(2).pow(63)))).toByteArray).isFailure)
        assert(Try(Cbor.encode(Mint(multiAsset(BigInt(Long.MinValue) - 1))).toByteArray).isFailure)
    }

    test("a repeated input in a UTxO map fails from version 9") {
        val input = value(TransactionInput(Hash(ByteString.fromHex("01" * 32)), 0))
        def out(coin: Long) = cborArray(address, value(Coin(coin)))
        val bytes = cbor(cborMap(input -> out(1), input -> out(2)))
        def read(pv: ProtocolVersion) =
            Cbor.decode(bytes).to(using Utxos.mapDecoder(pv)).valueTry
        assert(read(v8).get.values.map(_.value.coin.value).toSeq == Seq(2L))
        assertRejected(read(v9), "Repeated map key")
    }

    test("assets too big for the ledger's compact form fail at every version") {
        // 44 bytes per asset and 28 per policy, of at most 65535
        def ofSize(n: Int) = policies(
          p1 -> assets((1 to n).map(i => asset(f"$i%04x") -> 1L)*)
        )
        for
            read <- readers
            pv <- Seq(v8, v9, v12)
        do
            assert(read(pv, ofSize(1488)).get.assets(p1).size == 1488)
            assertRejected(read(pv, ofSize(1489)), "MultiAsset is too big to compact")
    }
}
