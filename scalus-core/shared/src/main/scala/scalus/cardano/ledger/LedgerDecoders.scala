package scalus.cardano.ledger

import io.bullet.borer.NullOptions.given
import io.bullet.borer.{Decoder, Reader, Tag}

/** The decoders of the types that the ledger reads in another way from protocol version 12, but
  * whose public decoders take no protocol version. Those read as below version 12, or more loosely.
  *
  * A decoder that knows the version imports the givens of [[LedgerDecoders.at]], which come before
  * the ones in the companion objects.
  *
  * @param pv
  *   protocol version 9 for the decoders below version 12, and 12 for those from it
  */
private[ledger] final class LedgerDecoders private (pv: ProtocolVersion) {

    private val dijkstra: Boolean = pv >= ProtocolVersion.dijkstraPV

    /** The decoder of a type of `size` fields that the ledger decodes with `RecD` below version 12,
      * see [[LedgerRecord.readBefore12]].
      */
    private def record[A](size: Int, typeName: String)(readFields: Reader => A): Decoder[A] =
        Decoder { r =>
            if dijkstra then
                val unbounded = r.readArrayOpen(size)
                r.readArrayClose(unbounded, readFields(r))
            else LedgerRecord.readBefore12(r, size, typeName)(readFields)
        }

    given Decoder[Anchor] = {
        given Decoder[String] = Decoder(LedgerStrings.readText(_))
        record(2, "Anchor")(r => Anchor(r.read[String](), r.read[DataHash]()))
    }

    given Decoder[GovActionId] =
        record(2, "GovActionId")(r => GovActionId(r.read[TransactionHash](), r.read[Int]()))

    given Decoder[VotingProcedure] =
        record(2, "VotingProcedure")(r => VotingProcedure(r.read[Vote](), r.read[Option[Anchor]]()))

    given Decoder[VotingProcedures] = Decoder(VotingProcedures.read(_)(using this))

    given Decoder[Constitution] =
        record(2, "Constitution")(r => Constitution(r.read[Anchor](), r.read[Option[ScriptHash]]()))

    given unitInterval: Decoder[UnitInterval] = Decoder { r =>
        val (numerator, denominator) = readRatio(r)
        if numerator > denominator then
            r.validationFailure(s"$numerator/$denominator is not in the unit interval")
        UnitInterval(numerator, denominator)
    }

    given nonNegativeInterval: Decoder[NonNegativeInterval] = Decoder { r =>
        val (numerator, denominator) = readRatio(r)
        NonNegativeInterval(numerator, denominator)
    }

    given exUnits: Decoder[ExUnits] = record(2, "ExUnits")(ExUnits.readFields)

    given Decoder[ExUnitPrices] = record(2, "ExUnitPrices")(r =>
        ExUnitPrices(r.read[NonNegativeInterval](), r.read[NonNegativeInterval]())
    )

    given Decoder[PoolVotingThresholds] = Decoder(PoolVotingThresholds.read(_))

    given Decoder[DRepVotingThresholds] = Decoder(DRepVotingThresholds.read(_))

    given Decoder[ProtocolParamUpdate] = Decoder(ProtocolParamUpdate.read(_)(using this))

    given Decoder[GovAction] = Decoder(GovAction.read(_)(using this))

    given Decoder[ProposalProcedure] = record(4, "ProposalProcedure")(r =>
        ProposalProcedure(
          r.read[Coin](),
          r.read[RewardAccount](),
          r.read[GovAction](),
          r.read[Anchor]()
        )
    )

    /** Reads the terms of a `BoundedRatio b Word64` (cardano-ledger-core, BaseTypes.hs), which is
      * not negative.
      *
      *   - Below version 12 (`decodeRationalWithTag` in cardano-ledger-binary, Plain.hs) the terms
      *     are any two integers, big ones too, and the bounds hold for the reduced fraction:
      *     `-1/-2` is `1/2`.
      *   - From version 12 (`decodeIntegralRational`) each term is a `Word64`.
      *
      * It returns the terms as written if each is a `Word64`, else the reduced ones.
      */
    private def readRatio(r: Reader): (BigInt, BigInt) = {
        r.readTag(Tag.Other(30))
        val unbounded = r.readArrayOpen(2)
        val numerator = readTerm(r)
        val denominator = readTerm(r)
        r.readArrayClose(unbounded, ())
        if denominator == 0 then r.validationFailure("The denominator of a fraction is 0")

        def isWord64(term: BigInt) = term >= 0 && term.bitLength <= 64
        if isWord64(numerator) && isWord64(denominator) then (numerator, denominator)
        else
            val divisor = numerator.gcd(denominator) * denominator.signum
            val reduced = (numerator / divisor, denominator / divisor)
            if !isWord64(reduced._1) || !isWord64(reduced._2) then
                r.validationFailure(
                  s"The terms of $numerator/$denominator must reduce to numbers from 0 to 2^64 - 1"
                )
            reduced
    }

    private def readBigNum(r: Reader): BigInt =
        BigInt(1, LedgerStrings.readBytes(r)(using pv).bytes)

    private def readTerm(r: Reader): BigInt = {
        if dijkstra && !(r.hasLong || r.hasOverLong) then
            r.unexpectedDataItem(expected = "Unsigned integer")
        val term =
            // borer reads a big integer of at most 64 bytes, and the ledger one of any size
            if r.tryReadTag(Tag.PositiveBigNum) then readBigNum(r)
            else if r.tryReadTag(Tag.NegativeBigNum) then -1 - readBigNum(r)
            else BigInt(r.read[java.math.BigInteger]())
        if dijkstra && term < 0 then
            r.validationFailure(s"A term of a fraction must not be negative, got $term")
        term
    }
}

private[ledger] object LedgerDecoders {

    /** The decoders below version 12 */
    val conway: LedgerDecoders = new LedgerDecoders(ProtocolVersion.conwayPV)

    private val from12: LedgerDecoders = new LedgerDecoders(ProtocolVersion.dijkstraPV)

    /** The decoders at the protocol version */
    def at(pv: ProtocolVersion): LedgerDecoders =
        if pv >= ProtocolVersion.dijkstraPV then from12 else conway
}
