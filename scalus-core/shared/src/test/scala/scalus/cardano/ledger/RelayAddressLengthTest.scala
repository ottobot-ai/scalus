package scalus.cardano.ledger

/** An IPv4 address of a pool relay has 4 bytes and an IPv6 address 16: the ledger's `decodeIPv4`
  * and `decodeIPv6` fail on fewer or more bytes, at every version (cardano-ledger-binary,
  * Decoding/Decoder.hs).
  */
class RelayAddressLengthTest extends RawTransactionTest {

    private def bytes(size: Int) = f"${0x40 + size}%02x" + "01" * size
    private def relay(ipv4: String, ipv6: String) =
        poolRegistration(relays = s"818400f6$ipv4$ipv6")

    private val versions = ProtocolVersion.valentinePV +: conwayVersions

    test("a relay with an IP address of another length is refused") {
        for size <- Seq(0, 3, 5, 16) do
            assertRefused(relay(bytes(size), "f6"), s"IPv4 address must have 4 bytes", versions)
        for size <- Seq(0, 4, 15, 17) do
            assertRefused(relay("f6", bytes(size)), s"IPv6 address must have 16 bytes", versions)
    }

    test("a relay with an IPv4 and an IPv6 address, one of them or none decodes") {
        for
            ipv4 <- Seq("f6", bytes(4))
            ipv6 <- Seq("f6", bytes(16))
        do assertDecodes(relay(ipv4, ipv6), versions)()
    }
}
