package scalus.cardano.ledger
package rules

import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.{platform, ByteString}
import scalus.uplc.test.SmallStack

/** The metadata rule checks all that metadata holds, however deep, on a small stack. */
class MetadataNestingTest extends AnyFunSuite, ValidatorRulesTestKit {

    private def validate(metadatum: Metadatum) = {
        val auxiliaryData: AuxiliaryData = AuxiliaryData.Metadata(Map(Word64(0) -> metadatum))
        val hash = platform.blake2b_256(ByteString.unsafeFromArray(KeepRaw(auxiliaryData).raw))
        val transaction = Transaction(
          TransactionBody(
            inputs = TaggedSortedSet.empty,
            outputs = IndexedSeq.empty,
            fee = Coin.zero,
            auxiliaryDataHash = Some(AuxiliaryDataHash.fromByteString(hash))
          ),
          TransactionWitnessSet.empty,
          auxiliaryData
        )
        MetadataValidator.validate(Context(), State(), transaction)
    }

    test("metadata nested 16,000 levels deep") {
        def nested(leaf: Metadatum): Seq[Metadatum] = {
            val zero: Metadatum = Metadatum.Int(0)
            Seq[Metadatum => Metadatum](
              held => Metadatum.List(Vector(zero, held)),
              held => Metadatum.Map(Map(zero -> held)),
              held => Metadatum.Map(Map(held -> zero))
            ).map(nest => (1 to 16_000).foldLeft(leaf)((held, _) => nest(held)))
        }
        SmallStack.run {
            for metadatum <- nested(Metadatum.Text("a" * 64)) do assert(validate(metadatum).isRight)
            for metadatum <- nested(Metadatum.Text("a" * 65)) do assert(validate(metadatum).isLeft)
        }
    }
}
