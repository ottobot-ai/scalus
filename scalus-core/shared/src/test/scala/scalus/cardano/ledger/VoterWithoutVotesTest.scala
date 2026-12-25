package scalus.cardano.ledger

/** The voting procedures of a transaction need at least one vote of each voter: the ledger's
  * decoder fails on an empty inner map, at every version that has votes (`DecCBOR
  * VotingProcedures`, Conway/Governance/Procedures.hs).
  */
class VoterWithoutVotesTest extends RawTransactionTest {

    private val voter = s"8202581c$keyHash"
    private val other = s"8204581c$keyHash"
    private val oneVote = s"a1825820${hash32}008201f6"

    test("a voter without votes is refused, alone or beside another") {
        for votes <- Seq(s"a1${voter}a0", s"a1${voter}bfff", s"a2$voter$oneVote${other}a0") do
            assertRefused(19 -> votes, "has no votes")
    }

    test("voters with a vote each decode") {
        assertDecodes(19 -> s"a1$voter$oneVote")(_.votingProcedures.exists(_.procedures.size == 1))
        assertDecodes(19 -> s"a2$voter$oneVote$other$oneVote")(
          _.votingProcedures.exists(_.procedures.size == 2)
        )
    }
}
