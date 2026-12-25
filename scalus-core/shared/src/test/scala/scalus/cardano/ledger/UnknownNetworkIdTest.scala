package scalus.cardano.ledger

import org.scalatest.funsuite.AnyFunSuite
import scalus.cardano.address.{Address, Network}
import scalus.uplc.builtin.ByteString

import scala.util.Try

/** A transaction with a network id other than 0 and 1 in the header of an address does not decode.
  *
  * The ledger refuses such a header while it decodes, at every protocol version and whatever the
  * `isValid` flag says: `decodeAddrStateLenientT` for an output and `decodeAccountAddressT` for a
  * reward account (cardano-ledger-core Address.hs).
  */
class UnknownNetworkIdTest extends AnyFunSuite {

    /** The CBOR of an address: the header of `kind` (its high four bits) and `networkId`, then
      * `rest`.
      */
    private def address(kind: Int, networkId: Int, rest: String): String =
        f"58${1 + rest.length / 2}%02x${kind << 4 | networkId}%02x$rest"

    private val keyHash = "05" * 28
    private val hash32 = "06" * 32
    private def account(networkId: Int) = address(14, networkId, keyHash)
    private def scriptAccount(networkId: Int) = address(15, networkId, keyHash)
    private def baseAddress(networkId: Int) = address(0, networkId, keyHash * 2)

    private def mapOutput(address: String) = s"a200${address}0101"
    private def proposal(account: String, action: String) =
        s"8401$account${action}8261615820$hash32"
    private val infoAction = "8106"

    /** The Shelley address kinds, from CIP-19, with the bytes after the header. */
    private val addressKinds: Seq[(Int, String)] =
        (0 to 3).map(_ -> keyHash * 2) ++ (4 to 5).map(_ -> (keyHash + "010203")) ++
            (6 to 7).map(_ -> keyHash)

    /** The places of a transaction that hold an address, each as fields of the body: the CBOR of
      * the values by their keys, for a network id.
      */
    private val positions: Seq[(String, Int => Map[Int, String])] =
        addressKinds.map((kind, rest) =>
            s"an output to an address of type $kind" ->
                ((id: Int) => Map(1 -> s"81${mapOutput(address(kind, id, rest))}"))
        ) ++ Seq(
          "an output in the array form" -> (id => Map(1 -> s"8182${baseAddress(id)}01")),
          "the collateral return output" -> (id => Map(16 -> mapOutput(baseAddress(id)))),
          "a withdrawal" -> (id => Map(5 -> s"a1${account(id)}00")),
          "a withdrawal of a script" -> (id => Map(5 -> s"a1${scriptAccount(id)}00")),
          "the reward account of a pool" -> (id =>
              Map(
                4 -> s"818a03581c${keyHash}5820${hash32}0000d81e820102${account(id)}81581c${keyHash}80f6"
              )
          ),
          "the return account of a proposal" -> (id =>
              Map(20 -> s"81${proposal(account(id), infoAction)}")
          ),
          "a target account of a treasury withdrawal" -> (id =>
              Map(20 -> s"81${proposal(account(1), s"8302a1${account(id)}01f6")}")
          )
        )

    private val conwayVersions = Seq(
      ProtocolVersion.conwayPV,
      ProtocolVersion.plominPV,
      ProtocolVersion.vanRossemPV,
      ProtocolVersion.dijkstraPV
    )

    /** Decodes a whole transaction with one input, no outputs, a zero fee and `fields`. */
    private def decode(fields: Map[Int, String], isValid: Boolean, version: ProtocolVersion) = {
        val all = (Map(0 -> s"81825820${hash32}00", 1 -> "80", 2 -> "00") ++ fields).toSeq.sorted
        val body = f"${0xa0 + all.size}%02x" + all.map((key, value) => f"$key%02x$value").mkString
        val flag = if isValid then "f5" else "f4"
        given ProtocolVersion = version
        Try(Transaction.fromCbor(ByteString.fromHex(s"84${body}a0${flag}f6").bytes))
    }

    private def messages(error: Throwable): Seq[String] =
        Iterator
            .iterate(error)(_.getCause)
            .takeWhile(_ != null)
            .map(e => String.valueOf(e.getMessage))
            .toSeq

    for (position, fields) <- positions do {
        test(s"$position with an unknown network id is refused, isValid or not") {
            for
                version <- conwayVersions
                isValid <- Seq(true, false)
                networkId <- Seq(2, 15)
            do
                val clue = s"network id $networkId, isValid $isValid, $version"
                val decoded = decode(fields(networkId), isValid, version)
                assert(decoded.isFailure, clue)
                val found = messages(decoded.failed.get)
                assert(found.exists(_.contains(s"Unknown network id $networkId")), s"$clue: $found")
        }

        test(s"$position with network id 0 or 1 decodes") {
            for
                version <- conwayVersions
                // from version 12 the form of a transaction on its own cannot say `isValid` false
                isValid <-
                    if version < ProtocolVersion.dijkstraPV then Seq(true, false) else Seq(true)
                networkId <- Seq(0, 1)
            do
                val decoded = decode(fields(networkId), isValid, version)
                assert(decoded.map(_.isValid).toOption.contains(isValid), s"$version: $decoded")
        }
    }

    // Before version 9 the ledger's decoder is lenient about pointers, and before version 7 about
    // trailing bytes, but never about the header.
    test("an unknown network id is refused before version 9 too") {
        for
            version <- Seq(ProtocolVersion.alonzoPV, ProtocolVersion.valentinePV)
            fields <- Seq[Int => Map[Int, String]](
              id => Map(1 -> s"8182${address(0, id, keyHash * 2)}01"),
              id => Map(5 -> s"a1${account(id)}00")
            )
        do
            assert(decode(fields(1), isValid = true, version).isSuccess, version)
            for networkId <- Seq(2, 15) do
                val decoded = decode(fields(networkId), isValid = true, version)
                assert(decoded.isFailure, version)
                assert(messages(decoded.failed.get).exists(_.contains("Unknown network id")))
    }

    test("Address.fromBytes still parses an address of an unknown network") {
        for kind <- Seq(6, 14) do
            val bytes = ByteString.fromHex(f"${kind << 4 | 2}%02x$keyHash")
            assert(Address.fromByteString(bytes).getNetwork.contains(Network.Other(2)))
    }
}
