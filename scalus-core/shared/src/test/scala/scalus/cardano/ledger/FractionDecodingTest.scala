package scalus.cardano.ledger

/** The terms of a fraction, a `BoundedRatio b Word64` in the ledger (cardano-ledger-core,
  * BaseTypes.hs): below protocol version 12 any two integers whose reduced fraction is in the
  * bounds, from it two `Word64`s.
  *
  * The verdicts for each pair of terms are those of the ledger's own decoder, run at versions 9, 11
  * and 12 in these places.
  */
class FractionDecodingTest extends RawTransactionTest {

    private val below12 = conwayVersions.filter(_ < ProtocolVersion.dijkstraPV)
    private val from12 = Seq(ProtocolVersion.dijkstraPV)

    private def fraction(numerator: String, denominator: String): String =
        s"d81e82$numerator$denominator"

    private def update(body: TransactionBody): ProtocolParamUpdate =
        body.proposalProcedures.toSeq.head.govAction match
            case GovAction.ParameterChange(_, update, _) => update
            case other                                   => fail(s"unexpected $other")

    private def terms(interval: UnitInterval) = (interval.numerator, interval.denominator)
    private def terms(interval: NonNegativeInterval) = (interval.numerator, interval.denominator)

    /** Places of a `UnitInterval`, with how to read it back */
    private val unit: Seq[(String => (Int, String), TransactionBody => (BigInt, BigInt))] = Seq(
      (
        i => poolRegistration(margin = i),
        _.certificates.toSeq.head match
            case pool: Certificate.PoolRegistration => terms(pool.margin)
            case other                              => fail(s"unexpected $other")
      ),
      (parameterChange(10, _), body => terms(update(body).expansionRate.get)),
      (parameterChange(11, _), body => terms(update(body).treasuryGrowthRate.get)),
      (
        i => parameterChange(25, s"85$i${fraction("01", "02") * 4}"),
        body => terms(update(body).poolVotingThresholds.get.motionNoConfidence)
      ),
      (
        i => parameterChange(26, s"8a${fraction("01", "02") * 9}$i"),
        body => terms(update(body).drepVotingThresholds.get.treasuryWithdrawal)
      ),
      (
        i => proposal(s"8504f680a0$i"),
        _.proposalProcedures.toSeq.head.govAction match
            case action: GovAction.UpdateCommittee => terms(action.threshold)
            case other                             => fail(s"unexpected $other")
      )
    )

    /** Places of a `NonNegativeInterval` */
    private val nonNegative: Seq[(String => (Int, String), TransactionBody => (BigInt, BigInt))] =
        Seq(
          (parameterChange(9, _), body => terms(update(body).poolPledgeInfluence.get)),
          (
            i => parameterChange(19, s"82$i${fraction("01", "02")}"),
            body => terms(update(body).executionCosts.get.priceMemory)
          ),
          (
            i => parameterChange(19, s"82${fraction("01", "02")}$i"),
            body => terms(update(body).executionCosts.get.priceSteps)
          ),
          (parameterChange(33, _), body => terms(update(body).minFeeRefScriptCoinsPerByte.get))
        )

    // 2^64 as a big number, and -1 as one
    private val big64 = "c249010000000000000000"
    private val bigMinus1 = "c34100"

    private val two63 = BigInt(2).pow(63)

    /** Terms, and what Scalus holds for them */
    private val reducedBelow12: Seq[((String, String), (BigInt, BigInt))] = Seq(
      ("20", "21") -> (1, 2), // -1/-2
      ("21", "21") -> (1, 1), // -2/-2
      ("00", "21") -> (0, 1), // 0/-2
      (bigMinus1, "21") -> (1, 2),
      (big64, big64) -> (1, 1),
      ("04", big64) -> (1, two63 / 2),
      ("02", big64) -> (1, two63),
      // terms of more than 64 bytes: 0/2^512, 2^519/2^520, -2^519/-2^520
      ("00", s"c2584101${"00" * 64}") -> (0, 1),
      (s"c2584180${"00" * 64}", s"c258420100${"00" * 64}") -> (1, 2),
      (s"c358417f${"ff" * 64}", s"c3584200${"ff" * 65}") -> (1, 2)
    )

    private val bothVersions: Seq[((String, String), (BigInt, BigInt))] = Seq(
      ("01", "02") -> (1, 2),
      ("02", "04") -> (2, 4), // kept as written
      ("00", "01") -> (0, 1),
      ("1b8000000000000000", "1b8000000000000000") -> (two63, two63),
      ("1b4000000000000000", "1b8000000000000000") -> (two63 / 2, two63),
      ("01", "1b8000000000000000") -> (1, two63),
      ("01", "1bffffffffffffffff") -> (1, two63 * 2 - 1),
      ("1bfffffffffffffffe", "1bffffffffffffffff") -> (two63 * 2 - 2, two63 * 2 - 1)
    )

    private val refused = Seq(
      "20" -> "02", // -1/2
      "01" -> "21", // 1/-2
      "01" -> "00",
      "00" -> "00",
      "01" -> "c249010000000000000001", // 1 / (2^64 + 1)
      "01" -> "c25f4102ff" // a big number in chunks
    )

    test("terms that are in the bounds at every version decode") {
        for (place, read) <- unit ++ nonNegative; ((n, d), expected) <- bothVersions do
            assertDecodes(place(fraction(n, d)))(read(_) == expected)
    }

    test(
      "below version 12 negative and big terms decode if the reduced fraction is in the bounds"
    ) {
        for (place, read) <- unit ++ nonNegative; ((n, d), expected) <- reducedBelow12 do
            assertDecodes(place(fraction(n, d)), below12)(read(_) == expected)
            for version <- from12 do
                assert(decode(Map(place(fraction(n, d))), isValid = true, version).isFailure)
    }

    test("a non-negative interval of 2^64 - 1 decodes") {
        for (place, read) <- nonNegative do
            assertDecodes(place(fraction("1bffffffffffffffff", "01")))(
              read(_) == (two63 * 2 - 1, BigInt(1))
            )
    }

    test("a fraction above 1 decodes only as a non-negative interval") {
        for (place, _) <- unit; (n, d) <- Seq("02" -> "01", "21" -> "20"); version <- conwayVersions
        do assert(decode(Map(place(fraction(n, d))), isValid = true, version).isFailure)
        for (place, read) <- nonNegative do
            assertDecodes(place(fraction("02", "01")))(read(_) == (BigInt(2), BigInt(1)))
            assertDecodes(place(fraction("21", "20")), below12)(read(_) == (BigInt(2), BigInt(1)))
    }

    test(
      "a fraction below 0, with a denominator of 0 or with a reduced term from 2^64 is refused"
    ) {
        for
            (place, _) <- unit ++ nonNegative
            (n, d) <- refused
            version <- conwayVersions
            isValid <- Seq(true, false)
        do
            val decoded = decode(Map(place(fraction(n, d))), isValid, version)
            assert(decoded.isFailure, s"$n/$d at $version")
    }
}
