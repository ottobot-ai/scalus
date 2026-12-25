package scalus.cardano.ledger

/** The port of a pool relay is a `Word16` in the ledger, at every version (`Port`,
  * cardano-ledger-core BaseTypes.hs).
  */
class RelayPortTest extends RawTransactionTest {

    private val versions = ProtocolVersion.valentinePV +: conwayVersions

    /** The two kinds of a relay that have a port. */
    private def relays(port: String) = Seq(
      poolRegistration(relays = s"818400${port}f6f6"),
      poolRegistration(relays = s"818301${port}63612e62")
    )

    private def port(body: TransactionBody): Option[Int] =
        body.certificates.toSeq
            .collectFirst { case pool: Certificate.PoolRegistration => pool.relays.head }
            .flatMap {
                case Relay.SingleHostAddr(port, _, _) => port
                case Relay.SingleHostName(port, _)    => port
                case Relay.MultiHostName(_)           => None
            }

    test("a relay port below 0 or above 65535 is refused") {
        for
            hex <- Seq("20", "1a00010000", "1a7fffffff")
            relay <- relays(hex)
        do assertRefused(relay, "Port must be between 0 and 65535", versions)
    }

    test("the relay ports 0 and 65535, and no port, decode") {
        for
            (hex, expected) <- Seq("00" -> Some(0), "19ffff" -> Some(65535), "f6" -> None)
            relay <- relays(hex)
        do assertDecodes(relay, versions)(port(_) == expected)
    }
}
