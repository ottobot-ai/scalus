package scalus.cardano.ledger

import io.bullet.borer.{Borer, Decoder, Encoder}
import scalus.serialization.cbor.Cbor

/** A number that is not one of an enumeration is an error of the input, not a defect of the decoder
  * (`decodeEnumBounded`,
  * libs/cardano-ledger-binary/src/Cardano/Ledger/Binary/Decoding/Decoder.hs:711-718).
  */
class EnumDecodingTest extends RawTransactionTest {

    private val unknown = Seq(-1, 23, 255, Int.MaxValue, Int.MinValue)

    private def check[A: Encoder: Decoder](known: Array[A], last: Int): Unit = {
        for value <- known do assert(Cbor.decode[A](Cbor.encode(value)) == value)
        for number <- unknown :+ (last + 1) do
            intercept[Borer.Error.ValidationFailure[?]](Cbor.decode[A](Cbor.encode(number)))
    }

    test("a vote is a number from 0 to 2")(check(Vote.values, 2))

    test("a language is a number from 0 to 3")(check(Language.values, 3))

    test("a transaction with a vote of 3 is refused, and with one of 2 not") {
        def votes(vote: String) = {
            val action = s"825820${hash32}00"
            19 -> s"a18202581c${keyHash}a1${action}82${vote}f6"
        }
        assertDecodes(votes("02"))()
        for vote <- Seq("03", "20", "18ff"); version <- conwayVersions do
            val decoded = decode(Map(votes(vote)), isValid = true, version)
            assert(
              decoded.failed.toOption.exists(_.isInstanceOf[Borer.Error.ValidationFailure[?]]),
              decoded
            )
    }
}
