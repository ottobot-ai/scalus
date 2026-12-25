package scalus.cardano.ledger

import io.bullet.borer.Borer
import org.scalatest.funsuite.AnyFunSuite
import scalus.serialization.cbor.Cbor
import scalus.uplc.builtin.ByteString
import scalus.utils.Hex.hexToBytes
import scalus.utils.Utils

/** Transactions are read without borer's limit of 1000 nesting levels, which a datum may exceed
  * (#423), and metadata and native scripts too. How deep they read and write does not depend on the
  * stack (NestingStackTest, MetadatumNestingTest and TimelockNestingTest, on the JVM).
  */
class RecursiveNestingTest extends AnyFunSuite {

    // the scripts and outputs here are those of protocol version 9
    private given ProtocolVersion = ProtocolVersion.conwayPV
    import RecursiveNestingTest.*

    test("metadata nested deeper than borer's limit decodes") {
        for levels <- Seq(1000, 1001, 16_000) do
            for hex <- Seq(nestedLists(levels), nestedMaps(levels)) do
                assert(reencoded(Cbor.decode[Metadatum](hex.hexToBytes)) == hex)
    }

    test("metadata in indefinite-length arrays and maps decodes as in definite ones") {
        // [_ [_ 0]] and {_ 0: {_ 1: 2}}
        assert(
          Cbor.decode[Metadatum]("9f9f00ffff".hexToBytes) ==
              Metadatum.List(Vector(Metadatum.List(Vector(Metadatum.Int(0)))))
        )
        assert(
          Cbor.decode[Metadatum]("bf00bf0102ffff".hexToBytes) ==
              Metadatum.Map(
                Map(Metadatum.Int(0) -> Metadatum.Map(Map(Metadatum.Int(1) -> Metadatum.Int(2))))
              )
        )
        val hex = nestedIndefiniteLists(16_000)
        assert(reencoded(Cbor.decode[Metadatum](hex.hexToBytes)) == nestedLists(16_000))
    }

    test("a break between a key and its value does not end an indefinite-length map") {
        // {_ 0: and the break
        intercept[Borer.Error[?]](Cbor.decode[Metadatum]("bf00ff".hexToBytes))
        // {_ 0: 1} is complete before its break
        assert(
          Cbor.decode[Metadatum]("bf0001ff".hexToBytes) ==
              Metadatum.Map(Map(Metadatum.Int(0) -> Metadatum.Int(1)))
        )
    }

    test("a transaction with metadata nested 20000 levels deep decodes") {
        val input =
            TransactionInput(TransactionHash.fromByteString(ByteString.fromHex("1" * 64)), 0)
        val body = TransactionBody(TaggedSortedSet(input), IndexedSeq.empty, Coin.zero)
        val metadata = AuxiliaryData.Metadata(Map(Word64(0) -> Metadatum.Int(0)))
        val cbor = Utils.bytesToHex(Transaction(body, TransactionWitnessSet.empty, metadata).toCbor)
        // the auxiliary data, `{0: 0}`, comes last: put the deep metadatum under its key
        assert(cbor.endsWith("a10000"))
        val deep = cbor.dropRight(2) + nestedLists(20000)
        val decoded = Transaction.fromCbor(deep.hexToBytes)
        val nested = decoded.auxiliaryData.get.value.getMetadata(Word64(0))
        assert(reencoded(nested) == nestedLists(20000))
        assert(Utils.bytesToHex(decoded.toCbor) == deep)
    }

    test("a native script decodes and encodes however deep it nests") {
        for levels <- Seq(499, 500, 501, 5_000, 20_000) do
            val hex = nestedAllOf(levels)
            assert(reencoded(Cbor.decode[Timelock](hex.hexToBytes)) == hex)
            val version = ProtocolVersion.vanRossemPV
            assert(Utils.bytesToHex(Timelock.fromCbor(hex.hexToBytes, version).toCbor) == hex)
            val script = Script.fromCbor(s"8200$hex".hexToBytes, version)
            assert(reencoded(script) == s"8200$hex")
    }
}

object RecursiveNestingTest {

    /** `value` encoded, in hexadecimal. */
    def reencoded[A: io.bullet.borer.Encoder](value: A): String =
        Utils.bytesToHex(Cbor.encode(value))

    /** `levels` arrays of one item around the integer 0. */
    def nestedLists(levels: Int): String = "81" * levels + "00"

    /** `levels` indefinite-length arrays of one item around the integer 0. */
    def nestedIndefiniteLists(levels: Int): String = "9f" * levels + "00" + "ff" * levels

    /** `levels` maps of one entry, its key 0, around the integer 0. */
    def nestedMaps(levels: Int): String = "a100" * levels + "00"

    /** `levels` AllOf around a signature: two arrays per AllOf, and one for the signature. */
    def nestedAllOf(levels: Int): String = "820181" * levels + "8200581c" + "00" * 28
}
