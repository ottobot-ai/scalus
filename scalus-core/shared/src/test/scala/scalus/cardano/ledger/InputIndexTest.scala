package scalus.cardano.ledger

/** The index of an input is a `Word16` in the ledger (`TxIx` in cardano-ledger-core, BaseTypes.hs),
  * at every version, wherever a body holds an input.
  */
class InputIndexTest extends RawTransactionTest {

    private val versions = ProtocolVersion.valentinePV +: conwayVersions

    /** The inputs, the collateral and the reference inputs, with an input of `index`. The other
      * transaction hash keeps it apart from the input that the transaction has.
      */
    private def positions(index: String): Seq[(Int, String)] =
        Seq(0, 13, 18).map(_ -> s"d9010281825820${"07" * 32}$index")

    private def inputs(body: TransactionBody, key: Int): Set[TransactionInput] = (key match
        case 0  => body.inputs
        case 13 => body.collateralInputs
        case 18 => body.referenceInputs
    ).toSet

    test("an input with an index below 0 or above 65535 is refused") {
        for index <- Seq("20", "1a00010000", "1a7fffffff"); position <- positions(index) do
            assertRefused(position, "The index of an input must be between 0 and 65535", versions)
        for position <- positions("1a80000000") do
            for version <- versions do
                assert(decode(Map(position), isValid = true, version).isFailure)
    }

    test("the indices 0 and 65535 decode, in a longer head too") {
        for
            (index, expected) <- Seq("00" -> 0, "19ffff" -> 65535, "1a0000ffff" -> 65535)
            position <- positions(index)
        do
            assertDecodes(position, versions)(body =>
                inputs(body, position._1).map(_.index) == Set(expected)
            )
    }
}
