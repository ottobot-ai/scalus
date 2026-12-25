package scalus.cardano.ledger

/** A fraction has the tag 30: the ledger's decoder of a `BoundedRatio` starts with `assertTag 30`,
  * at every version (`decodeRationalWithTag` in cardano-ledger-binary Plain.hs, and
  * `decodeIntegralRational` from version 12).
  */
class IntervalTagTest extends RawTransactionTest {

    /** The places of a transaction that hold a fraction, with the type that Scalus reads it as. */
    private val positions: Seq[(String, String => (Int, String))] = Seq(
      "the margin of a pool (UnitInterval)" -> (i => poolRegistration(margin = i)),
      "expansionRate (UnitInterval)" -> (parameterChange(10, _)),
      "the threshold of a committee (UnitInterval)" -> (i => proposal(s"8504f680a0$i")),
      "poolPledgeInfluence (NonNegativeInterval)" -> (parameterChange(9, _)),
      "the price of memory (NonNegativeInterval)" ->
          (i => parameterChange(19, s"82${i}d81e820102")),
      "minFeeRefScriptCoinsPerByte (NonNegativeInterval)" -> (parameterChange(33, _))
    )

    for (position, field) <- positions do {
        test(s"$position with another tag or none is refused") {
            for tag <- Seq("d81f", "dd", "d9001f", "") do
                for version <- conwayVersions; isValid <- Seq(true, false) do
                    val decoded = decode(Map(field(s"${tag}820102")), isValid, version)
                    // with the tag 30 the same field decodes, see the next test
                    assert(decoded.isFailure, s"tag $tag, $version")
        }

        test(s"$position with the tag 30 decodes, in its short and a longer form") {
            for tag <- Seq("d81e", "d9001e") do assertDecodes(field(s"${tag}820102"))()
        }
    }
}
