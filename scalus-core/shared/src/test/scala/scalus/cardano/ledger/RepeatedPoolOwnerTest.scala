package scalus.cardano.ledger

/** The owners of a pool registration are a set. From protocol version 9 the ledger's `decodeSet`
  * fails on a repeated element, and before it merges repeats (cardano-ledger-binary,
  * Decoding/Decoder.hs).
  */
class RepeatedPoolOwnerTest extends RawTransactionTest {

    private val owner = s"581c$keyHash"
    private val other = s"581c${"07" * 28}"
    private val repeated = "does not match the total count"

    private def owners(body: TransactionBody): Set[AddrKeyHash] =
        body.certificates.toSeq
            .collect { case pool: Certificate.PoolRegistration =>
                pool.poolOwners
            }
            .flatten
            .toSet

    test("a pool owner listed twice is refused from version 9, with or without the set tag") {
        for list <- Seq(s"82$owner$owner", s"83$owner$other$owner", s"9f$owner${owner}ff") do
            assertRefused(poolRegistration(owners = list), repeated)
            assertRefused(poolRegistration(owners = s"d90102$list"), repeated)
    }

    test("a pool owner listed twice is merged before version 9") {
        assertDecodes(
          poolRegistration(owners = s"82$owner$owner"),
          Seq(ProtocolVersion.vasilPV, ProtocolVersion.valentinePV)
        )(owners(_).map(_.toHex) == Set(keyHash))
    }

    test("no owner, and different owners in any order, decode") {
        assertDecodes(poolRegistration(owners = "80"))(owners(_).isEmpty)
        assertDecodes(poolRegistration(owners = s"82$owner$other"))(owners(_).size == 2)
        assertDecodes(poolRegistration(owners = s"d9010282$other$owner"))(owners(_).size == 2)
    }
}
