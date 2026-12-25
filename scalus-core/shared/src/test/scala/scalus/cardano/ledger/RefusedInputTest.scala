package scalus.cardano.ledger

import io.bullet.borer.{Borer, Decoder}
import scalus.serialization.cbor.Cbor
import scalus.uplc.builtin.ByteString

/** Input that a type refuses with `require`, or borer with an exception of its own, fails to decode
  * with borer's `ValidationFailure`. An `Error.General` says that a decoder has a defect.
  */
class RefusedInputTest extends RawTransactionTest {

    private val wide = "ff" * 31
    private def voters(value: String) = 19 -> s"a18202581c${keyHash}a1$value"

    /** What is refused, with a part of the message */
    private val fields: Seq[((Int, String), String)] = Seq(
      (14 -> s"d9010281581b${wide.take(54)}", "Hash must be 28 bytes, got 27"),
      (7 -> s"581f$wide", "Hash must be 32 bytes, got 31"),
      (proposal("8107"), "Invalid GovAction tag: 7"),
      (poolRegistration(relays = "818103"), "Invalid Relay tag: 3"),
      (voters(s"825820${hash32}1a000100008201f6"), "Gov action index must be between 0 and 65535"),
      (19 -> "a0", "VotingProcedures cannot be empty"),
      (5 -> "a0", "withdrawals"),
      (4 -> "d9010280", "expected non-empty"),
      (9 -> s"a1581c${keyHash}a15821${"00" * 33}01", "AssetName must be at most 32 bytes, got 33"),
      (proposal("8301f6822000"), "Major version"),
      // a tag of 2^63 + 5, which borer itself refuses with an `IllegalArgumentException`
      (14 -> s"db800000000000000581581c$keyHash", "value must be >= 0")
    )

    private def refusal(decode: => Any, reason: String): Unit = {
        val error = intercept[Borer.Error[?]](decode)
        assert(error.isInstanceOf[Borer.Error.ValidationFailure[?]], error)
        assert(error.getMessage.contains(reason), error)
    }

    test("a transaction with a field that a type refuses") {
        for (field, reason) <- fields; version <- conwayVersions do
            refusal(decode(Map(field), isValid = true, version).get, reason)
    }

    test("a transaction with a witness that a type refuses") {
        val version = ProtocolVersion.vanRossemPV
        for (witnesses, reason) <- Seq(
              s"a10081825821${"00" * 33}5840${"00" * 64}" -> "key must be 32 bytes, got 33",
              s"a10081825820${hash32}583f${"00" * 63}" -> "Signature must be 64 bytes, got 63",
              "a1058184002000820101" -> "edeemer index must be from 0",
              "a1058184000000822001" -> "ExUnits memory must be non-negative, got -1",
              "a1058184000000820120" -> "ExUnits steps must be non-negative, got -1",
              s"a104815841${"00" * 65}" -> "Bytes chunk 65 must be <= 64 bytes",
              s"a104815f5841${"00" * 65}ff" -> "Bytes chunk 65 must be <= 64 bytes",
              s"a10481c25841${"01" * 65}" -> "Bytes chunk 65 must be <= 64 bytes"
            )
        do
            refusal(
              decodeParts(Map.empty, witnesses, isValid = true, "f6", version).get,
              reason
            )
    }

    test("a script on its own and in an output") {
        val native = s"8200581b${wide.take(54)}"
        val reason = "Hash must be 28 bytes, got 27"
        val version = ProtocolVersion.vanRossemPV
        def bytes(hex: String) = ByteString.fromHex(hex).bytes
        refusal(Timelock.fromCbor(bytes(native), version), reason)
        refusal(Script.fromCbor(bytes(s"8200$native"), version), reason)
        val script = s"8200$native"
        val output = s"81a300581d61${keyHash}010003d81858${f"${script.length / 2}%02x"}$script"
        refusal(decode(Map(1 -> output), isValid = true, version).get, reason)
    }

    test("another exception of a decoder stays a General error") {
        val defect = Decoder[Int](_ => throw new NoSuchElementException("defect"))
        val error =
            intercept[Borer.Error.General[?]](Cbor.decode[Int](Cbor.encode(0))(using defect))
        assert(error.getCause.isInstanceOf[NoSuchElementException])
    }
}
