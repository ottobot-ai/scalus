package scalus.cardano.ledger

/** The types that the ledger decodes with `RecD` (cardano-ledger-binary, Decoding/Coders.hs) take
  * an array of an indefinite length from protocol version 12 only.
  */
class DefiniteRecordTest extends RawTransactionTest {

    private val anchor = s"82626162${bytes32}"
    private val actionId = s"82${bytes32}00"
    private val credential = s"8200581c$keyHash"
    private val half = "d81e820102"
    private val nativeScript = s"8200581c$keyHash"

    private def bytes32 = s"5820$hash32"

    /** `array`, of less than 24 elements, with an indefinite length */
    private def indefinite(array: String): String = s"9f${array.drop(2)}ff"

    private def vote(actionId: String, procedure: String): (Int, String) =
        19 -> s"a18202581c${keyHash}a1$actionId$procedure"

    private def proposalOf(action: String, anchor: String = anchor): String =
        s"8400$account$action$anchor"

    private def one(proposal: String): (Int, String) = 20 -> s"81$proposal"

    /** The certificate with `anchor` after `start` */
    private def certificate(start: String, anchor: String): (Int, String) =
        4 -> s"d9010281$start$anchor"

    /** Each record, and the field of a body that holds it */
    private val records: Seq[(String, String, String => (Int, String))] = Seq(
      ("the anchor of a cold key", anchor, certificate(s"830f$credential", _)),
      ("the anchor of a DRep", anchor, certificate(s"8410${credential}00", _)),
      ("the new anchor of a DRep", anchor, certificate(s"8312$credential", _)),
      ("the id of an action voted on", actionId, vote(_, "8201f6")),
      ("a vote", "8201f6", vote(actionId, _)),
      ("the anchor of a vote", anchor, a => vote(actionId, s"8201$a")),
      ("a proposal", proposalOf("8106"), one),
      ("the anchor of a proposal", anchor, a => one(proposalOf("8106", a))),
      ("the id before a parameter change", actionId, i => proposal(s"8400${i}a10000f6")),
      ("the id before a hard fork", actionId, i => proposal(s"8301${i}820a00")),
      ("the id before no confidence", actionId, i => proposal(s"8203$i")),
      ("the id before a committee", actionId, i => proposal(s"8504${i}80a0$half")),
      ("the id before a constitution", actionId, i => proposal(s"8305${i}82${anchor}f6")),
      ("a constitution", s"82${anchor}f6", c => proposal(s"8305f6$c")),
      ("the anchor of a constitution", anchor, a => proposal(s"8305f682${a}f6")),
      ("prices", s"82$half$half", parameterChange(19, _)),
      ("the units of a transaction", "820102", parameterChange(20, _)),
      ("the units of a block", "820102", parameterChange(21, _))
    )

    private def decodeWith(
        witnesses: String = "a0",
        auxiliaryData: String = "f6",
        version: ProtocolVersion
    ) = decodeParts(Map.empty, witnesses, true, auxiliaryData, version)

    private def assertFrom12(
        decode: ProtocolVersion => scala.util.Try[Transaction],
        clue: String
    ): Unit =
        for version <- conwayVersions do
            val decoded = decode(version)
            if version >= ProtocolVersion.dijkstraPV then
                assert(decoded.isSuccess, s"$clue at $version: $decoded")
            else assertRefused(decoded, "Array of a definite length", s"$clue at $version")

    test("a record of a definite length decodes, also with its length in 8 bytes") {
        for
            (name, record, field) <- records
            written <- Seq(record, s"9b${"00" * 7}0${record(1)}${record.drop(2)}")
            version <- conwayVersions
        do
            val decoded = decode(Map(field(written)), isValid = true, version)
            assert(decoded.isSuccess, s"$name at $version: $decoded")
    }

    test("a record of an indefinite length decodes from protocol version 12 only") {
        for (name, record, field) <- records do
            assertFrom12(v => decode(Map(field(indefinite(record))), isValid = true, v), name)
    }

    /** `array` with an indefinite length that ends before the first of its elements */
    private def closedFirst(array: String): String = s"9fff${array.drop(2)}"

    private def assertBefore12(
        decode: ProtocolVersion => scala.util.Try[Transaction],
        clue: String
    ): Unit =
        for version <- conwayVersions do
            val decoded = decode(version)
            assert(
              decoded.isSuccess == version < ProtocolVersion.dijkstraPV,
              s"$clue at $version: $decoded"
            )

    test("below protocol version 12 the fields of a record may follow an empty array") {
        // `decodeRecordNamed` around the constructor alone, then the fields (`RecD` in Coders.hs)
        for (name, record, field) <- records do
            assertBefore12(v => decode(Map(field(closedFirst(record))), isValid = true, v), name)
            for version <- conwayVersions do
                val short = field(closedFirst(record).dropRight(2))
                assert(decode(Map(short), isValid = true, version).isFailure, s"$name, short")
        assertBefore12(
          v => decodeWith(auxiliaryData = s"9fffa081$nativeScript", version = v),
          "auxiliary"
        )
        assertBefore12(
          v => decodeWith(witnesses = "a105a182000082009fff0102", version = v),
          "units"
        )
        val value = s"9fff01a1581c${keyHash}a14001"
        assertBefore12(
          v => decode(Map(1 -> s"8182581d61${keyHash}$value"), isValid = true, v),
          "value"
        )
    }

    test("a record that an era does not have is not read in that form before the era") {
        val value = s"8182581d61${keyHash}9fff01a1581c${keyHash}a14001"
        val auxiliary = s"9fffa081$nativeScript"
        def valueAt(v: ProtocolVersion) = decode(Map(1 -> value), isValid = true, v)
        def auxiliaryAt(v: ProtocolVersion) = decodeWith(auxiliaryData = auxiliary, version = v)
        assert(auxiliaryAt(ProtocolVersion.shelleyPV).isFailure)
        assert(auxiliaryAt(ProtocolVersion.allegraPV).isSuccess)
        assert(valueAt(ProtocolVersion.shelleyPV).isFailure)
        assert(valueAt(ProtocolVersion.allegraPV).isFailure)
        assert(valueAt(ProtocolVersion.maryPV).isSuccess)
    }

    test("auxiliary data in the array form is such a record") {
        val array = s"82a081$nativeScript"
        for version <- conwayVersions do
            assert(decodeWith(auxiliaryData = array, version = version).isSuccess)
        assertFrom12(v => decodeWith(auxiliaryData = indefinite(array), version = v), "auxiliary")
    }

    test("so are the units of a redeemer") {
        assertFrom12(v => decodeWith(witnesses = "a105a182000082009f0102ff", version = v), "map")
        for version <- conwayVersions.filter(_ < ProtocolVersion.dijkstraPV) do
            assert(decodeWith(witnesses = "a1058184000000820102", version = version).isSuccess)
            assertRefused(
              decodeWith(witnesses = "a10581840000009f0102ff", version = version),
              "Array of a definite length",
              s"$version"
            )
    }

    test(
      "the pair of data and units in a map of redeemers has a definite length at every version"
    ) {
        // decodeListLenOf in cardano-ledger-binary, Decoding/DecCBOR.hs
        for version <- conwayVersions do
            assert(decodeWith(witnesses = "a105a18200008200820102", version = version).isSuccess)
            assertRefused(
              decodeWith(witnesses = "a105a18200009f00820102ff", version = version),
              "Array of a definite length",
              s"$version"
            )
    }

    test("the pool's metadata may have an indefinite length at every version") {
        assertDecodes(poolRegistration(metadata = indefinite(s"82626162$bytes32")))()
    }
}
