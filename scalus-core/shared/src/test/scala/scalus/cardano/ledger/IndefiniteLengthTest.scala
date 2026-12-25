package scalus.cardano.ledger

import io.bullet.borer.{Cbor, Decoder, Encoder}
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.arbitrary
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.serialization.cbor.Cbor as ScalusCbor
import scalus.uplc.builtin.ByteString

import java.io.ByteArrayOutputStream

/** The ledger types decode from arrays and maps of an indefinite length, as in cardano-ledger
  * (`decodeRecordNamed`, `decodeRecordSum` and `decodeMap` in cardano-ledger-binary,
  * Decoding/Decoder.hs), and a record holds exactly its elements in both forms.
  */
class IndefiniteLengthTest
    extends AnyFunSuite,
      ScalaCheckPropertyChecks,
      ArbitraryInstances,
      TransactionBodyCbor {
    // Below protocol version 12 some records decode from a definite array only, see
    // DefiniteRecordTest
    private given ProtocolVersion = ProtocolVersion.dijkstraPV
    private val decoders = LedgerDecoders.at(ProtocolVersion.dijkstraPV)
    import decoders.given

    /** `cbor`, one item, with the arrays and maps held in less than `levels` others in the
      * indefinite-length form, except the pair of the lovelace and the assets of a value, which the
      * ledger reads from a definite array only
      */
    private def indefinite(cbor: Array[Byte], levels: Int = Int.MaxValue): Array[Byte] = {
        val out = new ByteArrayOutputStream
        var pos = 0
        var level = 0
        def copy(n: Int): Unit = {
            out.write(cbor, pos, n)
            pos += n
        }
        def item(): Unit = {
            val major = (cbor(pos) & 0xff) >> 5
            val info = cbor(pos) & 0x1f
            if info == 31 then
                // already indefinite, as the lists of a datum: its items up to the break
                copy(1)
                while (cbor(pos) & 0xff) != 0xff do item()
                copy(1)
            else definite(major, info)
        }
        def definite(major: Int, info: Int): Unit = {
            val headSize = if info < 24 then 1 else 1 + (1 << (info - 24))
            val argument =
                if info < 24 then BigInt(info) else BigInt(1, cbor.slice(pos + 1, pos + headSize))
            def container(start: Int, items: BigInt): Unit =
                if level >= levels then
                    copy(headSize)
                    for _ <- BigInt(0) until items do item()
                else
                    level += 1
                    pos += headSize
                    out.write(start)
                    for _ <- BigInt(0) until items do item()
                    out.write(0xff)
                    level -= 1
            // an array of a number and a map is a value
            val isValue = major == 4 && argument == 2 && {
                val number = cbor(pos + headSize) & 0xff
                val numberSize = if number < 24 then 1 else 1 + (1 << (number - 24))
                number < 28 && (cbor(pos + headSize + numberSize) & 0xff) >> 5 == 5
            }
            major match
                case 4 if isValue =>
                    copy(headSize)
                    item()
                    item()
                case 2 | 3 => copy(headSize + argument.toInt)
                case 4     => container(0x9f, argument)
                case 5     => container(0xbf, argument * 2)
                case 6 =>
                    copy(headSize)
                    item()
                case _ => copy(headSize)
        }
        item()
        assert(pos == cbor.length)
        out.toByteArray
    }

    private def decodesIndefinite[A: Arbitrary: Encoder](using
        OriginalCborByteArray ?=> Decoder[A]
    ): Unit =
        forAll { (a: A) =>
            val bytes = indefinite(ScalusCbor.encode(a))
            given OriginalCborByteArray = OriginalCborByteArray(bytes)
            assert(Cbor.decode(bytes).to[A].value == a, hex(bytes))
        }

    test("TransactionOutput")(decodesIndefinite[TransactionOutput])
    test("Value")(decodesIndefinite[Value])
    test("DatumOption")(decodesIndefinite[DatumOption])
    test("GovAction")(decodesIndefinite[GovAction])
    test("DRep")(decodesIndefinite[DRep])
    test("Relay")(decodesIndefinite[Relay])
    test("PoolVotingThresholds")(decodesIndefinite[PoolVotingThresholds])
    test("DRepVotingThresholds")(decodesIndefinite[DRepVotingThresholds])
    test("NonNegativeInterval")(decodesIndefinite[NonNegativeInterval])
    test("UnitInterval")(decodesIndefinite[UnitInterval])
    test("ProtocolParamUpdate")(decodesIndefinite[ProtocolParamUpdate])
    test("AuxiliaryData")(decodesIndefinite[AuxiliaryData])
    test("Certificate") {
        // from protocol version 12 the certificates without a deposit fail
        val certificates = arbitrary[Certificate].map {
            case Certificate.RegCert(credential, None) =>
                Certificate.RegCert(credential, Some(Coin(1)))
            case Certificate.UnregCert(credential, None) =>
                Certificate.UnregCert(credential, Some(Coin(1)))
            case certificate => certificate
        }
        decodesIndefinite[Certificate](using Arbitrary(certificates))
    }
    test("Block") {
        // KeepRaw and Sized compare the bytes they were read from too, which differ between the
        // forms: compare the bodies as the encoder writes their values
        def bodies(block: Block) =
            block.transactionBodies.map(b => hex(ScalusCbor.encode(b.value)))
        forAll { (block: Block) =>
            // the block, its header and its lists
            val bytes = indefinite(ScalusCbor.encode(block), levels = 2)
            given ProtocolVersion = ProtocolVersion.conwayPV
            given OriginalCborByteArray = OriginalCborByteArray(bytes)
            val decoded = Cbor.decode(bytes).to[Block].value
            assert(decoded.header == block.header)
            assert(bodies(decoded) == bodies(block))
            assert(decoded.transactionWitnessSets.size == block.transactionWitnessSets.size)
            assert(decoded.auxiliaryDataSet.keySet == block.auxiliaryDataSet.keySet)
            assert(decoded.invalidTransactions == block.invalidTransactions)
        }
    }

    test("a value with assets decodes in the indefinite form from protocol version 12") {
        // Up to protocol version 11 the ledger decodes the pair with `RecD` (Mary/Value.hs), which
        // looks for the break before the elements (`decodeCount`, Decoding/Coders.hs). From 12 it
        // uses `decodeRecordNamed`, which takes both forms.
        val assets = value(MultiAsset.asset(ScriptHash.fromHex("01" * 28), AssetName.empty, 1))
        def decode(item: Item, pv: ProtocolVersion) = {
            given ProtocolVersion = pv
            given OriginalCborByteArray = OriginalCborByteArray(cbor(item))
            // so that a failure is the decoder's own, not that of bytes it left unread
            Cbor.decode(cbor(item)).withPrefixOnly.to[Value].valueTry
        }
        val definite = cborArray(value(1), assets)
        val indefinite = indefiniteArray(value(1), assets)
        for pv <- Seq(ProtocolVersion.conwayPV, ProtocolVersion.vanRossemPV) do
            assert(decode(definite, pv).isSuccess, pv)
            assert(decode(indefinite, pv).isFailure, pv)
        val pv12 = ProtocolVersion.dijkstraPV
        assert(decode(indefinite, pv12).get == decode(definite, pv12).get)
        for array <- Seq[Seq[Item] => Item](cborArray(_*), indefiniteArray(_*)) do
            assert(decode(array(Seq(value(1))), pv12).isFailure)
            assert(decode(array(Seq(value(1), assets, value(1))), pv12).isFailure)
    }

    test("an output of any era decodes with a value in the indefinite form") {
        // the chain state may hold an output made at protocol version 12
        val address = value(ByteString.fromHex("61" + "01" * 28))
        val assets = value(MultiAsset.asset(ScriptHash.fromHex("01" * 28), AssetName.empty, 1))
        def decode(output: Item) = {
            given OriginalCborByteArray = OriginalCborByteArray(cbor(output))
            Cbor.decode(cbor(output)).to(using Decoder(TransactionOutput.readFromAnyEra(_))).value
        }
        val indefinite = decode(cborArray(address, indefiniteArray(value(1), assets)))
        assert(indefinite == decode(cborArray(address, cborArray(value(1), assets))))
    }

    test("a record with an element too many or too few fails in both forms") {
        def decode[A](item: Item)(using OriginalCborByteArray ?=> Decoder[A]) = {
            val bytes = cbor(item)
            given OriginalCborByteArray = OriginalCborByteArray(bytes)
            // so that a failure is the decoder's own, not that of bytes it left unread
            Cbor.decode(bytes).withPrefixOnly.to[A].valueTry
        }
        val keyHash = value(ByteString.fromHex("01" * 28))
        val address = value(ByteString.fromHex("61" + "01" * 28))
        val dataHash = value(ByteString.fromHex("02" * 32))
        val one = value(1)
        for array <- Seq[Seq[Item] => Item](cborArray(_*), indefiniteArray(_*)) do
            assert(decode[DRep](array(Seq(value(0), keyHash))).isSuccess)
            assert(decode[DRep](array(Seq(value(0), keyHash, one))).isFailure)
            assert(decode[DRep](array(Seq(value(0)))).isFailure)
            assert(decode[DRep](array(Seq(value(2)))).get == DRep.AlwaysAbstain)
            assert(decode[DRep](array(Seq(value(2), one))).isFailure)
            assert(decode[GovAction](array(Seq(value(6)))).get == GovAction.InfoAction)
            assert(decode[GovAction](array(Seq(value(6), one))).isFailure)
            assert(decode[Relay](array(Seq(value(2), value("a.example")))).isSuccess)
            assert(decode[Relay](array(Seq(value(2), value("a.example"), one))).isFailure)
            assert(decode[TransactionOutput](array(Seq(address, one))).isSuccess)
            assert(decode[TransactionOutput](array(Seq(address, one, dataHash))).isSuccess)
            assert(decode[TransactionOutput](array(Seq(address, one, dataHash, one))).isFailure)
            assert(decode[TransactionOutput](array(Seq(address))).isFailure)
    }

    test("an output map with an unknown or a repeated key fails in both forms") {
        val address = 0 -> value(ByteString.fromHex("61" + "01" * 28))
        val amount = 1 -> value(1)
        def decode(fields: (Int, Item)*)(indefinite: Boolean) = {
            val bytes = bodyBytes(fields, indefinite)
            given OriginalCborByteArray = OriginalCborByteArray(bytes)
            Cbor.decode(bytes).to[TransactionOutput].valueTry
        }
        for indefinite <- Seq(false, true) do
            assert(decode(address, amount)(indefinite).isSuccess)
            assertRejected(decode(address, amount, 4 -> value(1))(indefinite), "Unknown key 4")
            assertRejected(decode(address, amount, amount)(indefinite), "Repeated key 1")
    }

    test("a string of an indefinite length holds only chunks of a definite length") {
        // decodeBytesIndefLen and decodeStringIndefLen in cardano-ledger-binary, Decoding/Decoder.hs
        def decode[A: Decoder](hex: String) =
            Cbor.decode(ByteString.fromHex(hex).bytes).to[A].valueTry
        val bytes = ByteString.fromHex("0102")
        assert(decode[ByteString]("5f41014102ff").get == bytes)
        assert(decode[Metadatum]("5f41014102ff").get == Metadatum.Bytes(bytes))
        assert(decode[Metadatum]("7f61616162ff").get == Metadatum.Text("ab"))
        for nested <- Seq("5f5f4101ff4102ff", "5f41015f4102ffff", "5f5fffff") do
            assert(decode[ByteString](nested).isFailure, nested)
            assert(decode[Metadatum](nested).isFailure, nested)
        for nested <- Seq("7f7f6161ff6162ff", "7f61617f6162ffff", "7f7fffff") do
            assert(decode[Metadatum](nested).isFailure, nested)
    }

    test("a parameter update with an unknown or a repeated key fails in both forms") {
        // updateField in cardano-ledger-core Core/PParams.hs:257-293; the keys are the tags of the
        // Conway parameters, conway.cddl `protocol_param_update`
        val fee = 0 -> value(44)
        def decode(fields: (Int, Item)*)(indefinite: Boolean) =
            Cbor.decode(bodyBytes(fields, indefinite)).to[ProtocolParamUpdate].valueTry
        for indefinite <- Seq(false, true) do
            assert(
              decode(fee)(indefinite).get == ProtocolParamUpdate(minFeeA = Some(Coin(44)))
            )
            assertRejected(decode(fee, fee)(indefinite), "Repeated key 0")
            for key <- Seq(12, 13, 14, 15, 34, 37, 100) do
                assertRejected(decode(fee, key -> value(1))(indefinite), s"Unknown key $key")
    }
}
