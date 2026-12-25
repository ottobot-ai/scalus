package scalus.cardano.ledger

/** The whole numbers of a protocol-parameter update have the widths of `ConwayPParams`
  * (Conway/PParams.hs): the ledger's decoder fails on a value outside them.
  */
class ParameterUpdateWidthTest extends RawTransactionTest {

    private def update(body: TransactionBody): ProtocolParamUpdate =
        body.proposalProcedures.toSeq.map(_.govAction).head match
            case GovAction.ParameterChange(_, update, _) => update
            case action                                  => fail(s"$action")

    /** The keys of `Word16` parameters. */
    private val word16 = Seq[(Int, ProtocolParamUpdate => Option[Int])](
      4 -> (_.maxBlockHeaderSize),
      8 -> (_.nOpt),
      23 -> (_.collateralPercentage),
      24 -> (_.maxCollateralInputs),
      27 -> (_.minCommitteeSize)
    )

    /** The keys of `Word32` parameters. */
    private val word32 = Seq[(Int, ProtocolParamUpdate => Option[Long])](
      2 -> (_.maxBlockBodySize),
      3 -> (_.maxTxSize),
      7 -> (_.maxEpoch),
      22 -> (_.maxValueSize),
      28 -> (_.committeeTermLimit),
      29 -> (_.governanceActionValidityPeriod),
      32 -> (_.drepInactivityPeriod)
    )

    test("a Word16 parameter below 0 or above 65535 is refused") {
        for
            (key, _) <- word16
            value <- Seq("20", "1a00010000")
        do assertRefused(parameterChange(key, value), "must be between 0 and 65535")
    }

    test("a Word32 parameter below 0 or from 2^32 is refused") {
        for
            (key, _) <- word32
            value <- Seq("20", "1b0000000100000000")
        do assertRefused(parameterChange(key, value), "must be between 0 and 2^32 - 1")
    }

    test("a Word16 parameter of 0 and of 65535 decodes") {
        for
            (key, field) <- word16
            (hex, value) <- Seq("00" -> 0, "19ffff" -> 65535)
        do assertDecodes(parameterChange(key, hex))(body => field(update(body)).contains(value))
    }

    test("a Word32 parameter of 0, 65536, 2^31 and 2^32 - 1 decodes") {
        for
            (key, field) <- word32
            (hex, value) <- Seq(
              "00" -> 0L,
              "1a00010000" -> 65536L,
              "1a80000000" -> (1L << 31),
              "1affffffff" -> ((1L << 32) - 1)
            )
        do assertDecodes(parameterChange(key, hex))(body => field(update(body)).contains(value))
    }
}
