package scalus.cardano.address

import scalus.cardano.ledger.{ProtocolVersion, RawTransactionTest}
import scalus.uplc.builtin.ByteString

/** The address of an output is a Shelley payment address or a Byron address that the ledger
  * decodes: `decodeAddrStateLenientT` (cardano-ledger-core Address.hs) takes the header 0x82 for a
  * Byron address and decodes that whole, and fails on another header with the high bit set, at
  * every version.
  */
class OutputAddressDecodingTest extends RawTransactionTest {

    private val versions =
        Seq(ProtocolVersion.alonzoPV, ProtocolVersion.valentinePV) ++ conwayVersions

    private def bytes(hex: String) = f"58${hex.length / 2}%02x$hex"

    /** The places that hold an output address: an output as an array and as a map, and the
      * collateral return.
      */
    private def positions(address: String) = Seq(
      1 -> s"8182${bytes(address)}01",
      1 -> s"81a200${bytes(address)}0101",
      16 -> s"a200${bytes(address)}0101"
    )

    private def assertAddressRefused(address: String, reason: String): Unit =
        positions(address).foreach(assertRefused(_, reason, versions))

    private def assertAddressDecodes(address: String): Unit =
        positions(address).foreach { field =>
            assertDecodes(field, versions) { body =>
                val outputs = body.outputs ++ body.collateralReturnOutput
                outputs.map(_.value.address.toBytes) == Seq(ByteString.fromHex(address))
            }
        }

    private def crc(payload: String) =
        ParsedByronAddress.computeCrc32(ByteString.fromHex(payload).bytes)

    private def byronOf(payload: String): String =
        s"82d818${bytes(payload)}1a${f"${crc(payload)}%08x"}"

    private val root = s"581c$keyHash"
    private def attributes(map: String) = byronOf(s"83$root${map}00")
    private val byron = attributes("a0")

    test("an output to a reward account is refused") {
        for header <- Seq("e0", "e1", "f0", "f1") do
            assertAddressRefused(s"$header$keyHash", "A reward account cannot be the address")
    }

    test("an output to an address with another header that has the high bit is refused") {
        for header <- Seq("80", "81", "83", "8f") do
            assertAddressRefused(s"$header${byron.drop(2)}", "Byron address")
            assertAddressRefused(s"$header$keyHash", "Byron address")
        for header <- Seq("90", "a1", "b1", "c0", "d1") do
            assertAddressRefused(s"$header$keyHash", "Unsupported address type")
    }

    test("an output to a Byron address that the ledger decodes is accepted") {
        val payload = s"83${root}a000"
        for address <- Seq(
              byron,
              byronOf(s"83${root}a002"),
              attributes("a1024101"), // the network magic 1
              attributes("a102451affffffff"),
              attributes("a101444301ab02"), // a derivation path of 3 bytes
              attributes("a1014140"), // an empty one
              attributes("a301444301ab0202410118ff420000"), // and an unknown attribute, 255
              attributes("a10040"), // the unknown attribute 0
              // heads that are longer than they need to be
              s"82d90018${bytes(payload)}1a${f"${crc(payload)}%08x"}",
              s"82d81859${f"${payload.length / 2}%04x"}${payload}1a${f"${crc(payload)}%08x"}",
              s"82d818${bytes(payload)}1b${f"${crc(payload)}%016x"}",
              byronOf(s"9803${root}a000"),
              byronOf(s"8359001c${keyHash}a000"),
              attributes("b80118024101"),
              attributes("a102580101")
            )
        do assertAddressDecodes(address)
    }

    test("an output to a Byron address that the ledger cannot decode is refused") {
        for address <- Seq(
              "82",
              s"82$keyHash", // no Byron address
              byron.dropRight(2),
              byron + "00",
              byron.dropRight(8) + f"${crc(s"83${root}a000") ^ 1}%08x",
              byron.replaceFirst("82d818", "82d819"),
              byronOf(s"82${root}a0"),
              byronOf(s"84${root}a00000"),
              byronOf(s"83${root}a00000"),
              byronOf(s"83581b${"05" * 27}a000"),
              byronOf(s"83${root}a001"), // the type 1
              byronOf(s"83${root}a01800"),
              attributes("bfff"),
              attributes("a219010002410100"),
              attributes("a11901004101"), // the key 256
              attributes("a20241010241" + "01"), // the key 2 twice
              attributes("a20241010141" + "40"), // the key 2 before the key 1
              attributes("a1024118"),
              attributes("a102421801"), // the network magic 1 in two bytes
              attributes("a102420101"),
              attributes("a102491b0000000100000000"),
              attributes("a1024120"),
              attributes("a1014101"),
              attributes("a10143580101"),
              attributes("a101424000")
            )
        do assertAddressRefused(address, "Byron")
    }
}
