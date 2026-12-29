package scalus.cardano.ledger

import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.ByteString

import scala.util.Try

/** Decodes whole transactions written by hand, so that a test can hold bytes the encoders never
  * write. The values of the body fields are hex strings of CBOR.
  */
trait RawTransactionTest extends AnyFunSuite {

    protected val keyHash: String = "05" * 28
    protected val hash32: String = "06" * 32

    /** A reward account of a key on mainnet. */
    protected val account: String = s"581de1$keyHash"

    /** The versions with the bodies of Conway and Dijkstra. */
    protected val conwayVersions: Seq[ProtocolVersion] = Seq(
      ProtocolVersion.conwayPV,
      ProtocolVersion.plominPV,
      ProtocolVersion.vanRossemPV,
      ProtocolVersion.dijkstraPV
    )

    /** Decodes a transaction with one input, no outputs, a zero fee and `fields`, by their keys,
      * all below 24.
      */
    protected def decode(
        fields: Map[Int, String],
        isValid: Boolean,
        version: ProtocolVersion
    ): Try[Transaction] = decodeParts(fields, "a0", isValid, "f6", version)

    /** Decodes the transaction of [[decode]] with this witness set and this auxiliary data. */
    protected def decodeParts(
        fields: Map[Int, String],
        witnesses: String,
        isValid: Boolean,
        auxiliaryData: String,
        version: ProtocolVersion
    ): Try[Transaction] = {
        val all = (Map(0 -> s"81825820${hash32}00", 1 -> "80", 2 -> "00") ++ fields).toSeq.sorted
        val body = f"${0xa0 + all.size}%02x" + all.map((key, value) => f"$key%02x$value").mkString
        val flag = if isValid then "f5" else "f4"
        given ProtocolVersion = version
        Try(Transaction.fromCbor(ByteString.fromHex(s"84$body$witnesses$flag$auxiliaryData").bytes))
    }

    /** The messages of `error` and its causes. */
    protected def messages(error: Throwable): Seq[String] =
        Iterator
            .iterate(error)(_.getCause)
            .takeWhile(_ != null)
            .map(e => String.valueOf(e.getMessage))
            .toSeq

    /** Asserts that a transaction with `field` fails to decode for `reason`, `isValid` or not. */
    protected def assertRefused(
        field: (Int, String),
        reason: String,
        versions: Seq[ProtocolVersion] = conwayVersions
    ): Unit =
        for
            version <- versions
            isValid <- Seq(true, false)
        do
            val decoded = decode(Map(field), isValid, version)
            assertRefused(decoded, reason, s"$field, isValid $isValid, $version")

    /** Asserts that decoding failed for `reason`. */
    protected def assertRefused(decoded: Try[?], reason: String, clue: => String): Unit = {
        assert(decoded.isFailure, clue)
        val found = messages(decoded.failed.get)
        assert(found.exists(_.contains(reason)), s"$clue: $found")
    }

    /** Asserts that a transaction with `field` decodes, and that its body passes `check`. */
    protected def assertDecodes(
        field: (Int, String),
        versions: Seq[ProtocolVersion] = conwayVersions
    )(check: TransactionBody => Boolean = _ => true): Unit =
        for
            version <- versions
            // from version 12 the form of a transaction on its own cannot say `isValid` false
            isValid <- if version < ProtocolVersion.dijkstraPV then Seq(true, false) else Seq(true)
        do
            val decoded = decode(Map(field), isValid, version)
            assert(decoded.map(_.isValid).toOption.contains(isValid), s"$field, $version: $decoded")
            assert(check(decoded.get.body.value), s"$field, $version: $decoded")

    /** The certificate field with one pool registration, `margin` and the later parts in hex. */
    protected def poolRegistration(
        margin: String = "d81e820102",
        owners: String = s"81581c$keyHash",
        relays: String = "80",
        metadata: String = "f6"
    ): (Int, String) =
        4 -> s"818a03581c${keyHash}5820${hash32}0000$margin$account$owners$relays$metadata"

    /** The proposal field with one proposal of `action`. */
    protected def proposal(action: String): (Int, String) =
        20 -> s"818401$account${action}8261615820$hash32"

    /** The proposal field with an update of one protocol parameter. */
    protected def parameterChange(key: Int, value: String): (Int, String) = {
        val keyHex = if key < 24 then f"$key%02x" else f"18$key%02x"
        proposal(s"8400f6a1$keyHex${value}f6")
    }
}
