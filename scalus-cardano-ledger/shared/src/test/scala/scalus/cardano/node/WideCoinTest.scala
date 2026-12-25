package scalus.cardano.node

import scalus.cardano.address.{Network, StakeAddress, StakePayload}
import scalus.cardano.ledger.*
import scalus.cardano.txbuilder.TxBuilder
import scalus.testing.kit.Party.*
import scalus.uplc.builtin.ByteString

import scala.collection.immutable.SortedMap

/** Transactions that hold a coin of 2^63 lovelace or more, up to 2^64 - 1, and that the ledger
  * accepts.
  *
  * No account or output of the state holds so much. A valid transaction can state it where no rule
  * bounds the amount. A phase-2-invalid one can state it in more places, as the certificate and
  * governance rules do not run for it, and it can balance it with the refund that a DRep
  * deregistration states (`conwayDRepRefundsTxCerts`,
  * eras/conway/impl/src/Cardano/Ledger/Conway/TxCert.hs).
  */
class WideCoinTest extends BalancedTransactionTest {

    private val account = RewardAccount(
      StakeAddress(
        Network.Mainnet,
        StakePayload.Stake(StakeKeyHash.fromByteString(Bob.addrKeyHash))
      )
    )

    private def proposal(deposit: Coin, action: GovAction)(body: TransactionBody) =
        body.copy(proposalProcedures =
            TaggedOrderedSet.from(
              Seq(
                ProposalProcedure(
                  deposit,
                  account,
                  action,
                  Anchor("https://example.org", DataHash.fromHex("00" * 32))
                )
              )
            )
        )

    private def poolRegistration(pledge: Coin, cost: Coin) = Certificate.PoolRegistration(
      operator = Bob.addrKeyHash,
      vrfKeyHash = VrfKeyHash.fromByteString(ByteString.fill(32, 1)),
      pledge = pledge,
      cost = cost,
      margin = UnitInterval(1, 2),
      rewardAccount = account,
      poolOwners = Set(Bob.addrKeyHash),
      relays = IndexedSeq.empty,
      poolMetadata = None
    )

    private val poolDeposit = Coin(params.stakePoolDeposit)
    private val proposalDeposit = Coin(params.govActionDeposit)

    /** What a transaction states, the deposits it pays, and how it states it */
    private type Case = (String, Coin, TransactionBody => TransactionBody)

    private def valid(wide: Coin): Seq[Case] = Seq(
      ("a pledge", poolDeposit, certificates(Seq(poolRegistration(wide, Coin.ada(500))))),
      ("a pool cost", poolDeposit, certificates(Seq(poolRegistration(Coin.zero, wide)))),
      (
        "a treasury withdrawal",
        proposalDeposit,
        proposal(proposalDeposit, GovAction.TreasuryWithdrawals(Map(account -> wide), None))
      ),
      (
        "new parameters",
        proposalDeposit,
        proposal(
          proposalDeposit,
          GovAction.ParameterChange(
            None,
            ProtocolParamUpdate(
              minFeeA = Some(wide),
              minFeeB = Some(wide),
              keyDeposit = Some(wide),
              poolDeposit = Some(wide),
              minPoolCost = Some(wide),
              adaPerUtxoByte = Some(wide),
              governanceActionDeposit = Some(wide),
              drepDeposit = Some(wide)
            ),
            None
          )
        )
      )
    )

    /** Each with a DRep deregistration that states a refund of `wide` */
    private def invalid(wide: Coin): Seq[Case] = {
        val refund = Certificate.UnregDRepCert(held, wide)
        def deregister(others: Certificate*) = certificates(refund +: others)
        Seq(
          ("an output", -wide, deregister()),
          ("a donation", Coin.zero, b => deregister()(b).copy(donation = Some(wide))),
          (
            "the value of the treasury",
            -wide,
            b => deregister()(b).copy(currentTreasuryValue = Some(wide))
          ),
          (
            "a withdrawal",
            Coin.zero - wide,
            b =>
                deregister()(b).copy(
                  withdrawals = Some(Withdrawals(SortedMap(account -> wide))),
                  donation = Some(wide)
                )
          ),
          (
            "the deposit of a registration",
            Coin(keyDeposit) - wide,
            deregister(Certificate.RegCert(fresh, Some(wide)))
          ),
          (
            "the refund of a deregistration",
            -Coin(keyDeposit) - wide,
            deregister(Certificate.UnregCert(held, Some(wide)))
          ),
          (
            "the deposit of a DRep",
            Coin(dRepDeposit) - wide,
            deregister(Certificate.RegDRepCert(fresh, wide, None))
          ),
          (
            "the deposit of a proposal",
            proposalDeposit - wide,
            b => proposal(wide, GovAction.InfoAction)(deregister()(b))
          )
        )
    }

    private val two64 = BigInt(2).pow(64)

    test("a transaction without redeemers can state any collateral return and total collateral") {
        val max = Coin.fromBigInt(two64 - 1)
        val e = emulator(alwaysOk)
        val built = TxBuilder(env)
            .payTo(Bob.address, Value.ada(10))
            .complete(e.utxos.filter(_._2.address == alice), alice)
            .transaction
        val extraFee = Coin(100_000)
        val tx = built.withBody { body =>
            val index = body.outputs.lastIndexWhere(_.value.address == alice)
            val change = Output(alice, Value(body.outputs(index).value.value.coin - extraFee))
            body.copy(
              fee = body.fee + extraFee,
              outputs = body.outputs.updated(index, Sized(change)),
              collateralReturnOutput = Some(Sized(Output(alice, Value(max)))),
              totalCollateral = Some(max)
            )
        }
        val signed = Transaction
            .fromCbor(Alice.signer.sign(tx).toCbor)(using params.protocolVersion)
        assert(signed.body.value.totalCollateral.contains(max))
        assert(e.submitSync(signed).isRight)
    }

    // the outputs hold the wide amount and what Alice's inputs hold, below 2^64 together
    for wide <- Seq(BigInt(2).pow(63), two64 - BigInt(10).pow(13)).map(Coin.fromBigInt) do {
        val lovelace = s"${wide.toBigInt} lovelace"

        for (name, deposits, change) <- valid(wide) do
            test(s"a valid transaction with $name of $lovelace is accepted") {
                assert(failures(isValid = true, deposits)(change) == Nil)
            }

        for (name, deposits, change) <- invalid(wide) do {
            test(s"a phase-2-invalid transaction with $name of $lovelace is accepted") {
                assert(failures(isValid = false, deposits)(change) == Nil)
            }

            test(s"the same with $name of $lovelace, 1 lovelace off balance, is refused") {
                assert(
                  failures(isValid = false, deposits + Coin(1))(change) ==
                      Seq("ValueNotConservedUTxO")
                )
            }
        }
    }
}
