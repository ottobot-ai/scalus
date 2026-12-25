package scalus.cardano.ledger

/** The languages of the cost models in a protocol-parameter update are `Word8` in the ledger, and
  * one that it does not know decodes (`mkCostModelsLenient`, cardano-ledger-core
  * Plutus/CostModels.hs).
  */
class CostModelLanguageTest extends RawTransactionTest {

    private def costModel(language: String) =
        parameterChange(18, s"a1${language}98a6${"01" * 166}")

    test("a cost model for a language below 0 or above 255 is refused") {
        for language <- Seq("20", "190100", "1a7fffffff") do
            assertRefused(costModel(language), "The language of a cost model must be between")
    }

    test("a cost model for the language 0, 4 and 255 decodes") {
        for (hex, language) <- Seq("00" -> 0, "04" -> 4, "18ff" -> 255) do
            assertDecodes(costModel(hex)) { body =>
                body.proposalProcedures.toSeq.map(_.govAction).exists {
                    case GovAction.ParameterChange(_, update, _) =>
                        update.costModels.exists(_.models.keySet == Set(language))
                    case _ => false
                }
            }
    }
}
