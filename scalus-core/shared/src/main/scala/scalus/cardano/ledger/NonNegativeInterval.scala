package scalus.cardano.ledger

import io.bullet.borer.*
import upickle.default.{readwriter as upickleReadwriter, ReadWriter as UpickleReadWriter}
import scalus.cardano.ledger.internal.RationalToDouble
import scalus.uplc.builtin.{BuiltinList, Data, FromData, ToData}
import scalus.uplc.builtin.Builtins.{iData, listData, unIData, unListData}

/** Represents a non-negative interval in the Cardano blockchain.
  *
  * A non-negative interval is represented as a fraction with a numerator and denominator, where
  * both are non-negative and the denominator is positive.
  *
  * The terms are below 2^64: the ledger reads and holds each as a `Word64` (cardano-ledger
  * BaseTypes.hs, `BoundedRatio`).
  *
  * @param numerator
  *   The numerator of the fraction (non-negative)
  * @param denominator
  *   The denominator of the fraction (positive)
  */
final class NonNegativeInterval(val numerator: BigInt, val denominator: BigInt) {
    // Validate constraints
    require(numerator >= 0, "Numerator must be non-negative")
    require(denominator > 0, "Denominator must be positive")
    require(
      numerator.bitLength <= 64 && denominator.bitLength <= 64,
      s"The terms of $numerator/$denominator must be below 2^64"
    )

    def this(numerator: Long, denominator: Long) = this(BigInt(numerator), BigInt(denominator))

    override def equals(obj: Any): Boolean = {
        obj match {
            case other: NonNegativeInterval =>
                val reducedThis = this.reduce
                val reducedOther = other.reduce
                reducedThis.numerator == reducedOther.numerator && reducedThis.denominator == reducedOther.denominator
            case _ => false
        }
    }

    override def hashCode(): Int = {
        val r = this.reduce
        (r.numerator, r.denominator).hashCode()
    }

    override def toString: String = s"NonNegativeInterval($numerator,$denominator)"

    def copy(
        numerator: BigInt = this.numerator,
        denominator: BigInt = this.denominator
    ): NonNegativeInterval =
        new NonNegativeInterval(numerator, denominator)

    /** Multiplication operation with Int.
      *
      * @param factor
      *   The Int to multiply by
      * @return
      *   The product as a reduced NonNegativeInterval
      * @throws IllegalArgumentException
      *   if factor is negative
      */
    def *(factor: Int): NonNegativeInterval = {
        require(factor >= 0, "Factor must be non-negative")
        if factor == 0 then {
            NonNegativeInterval.zero
        } else {
            val newNumerator = this.numerator * BigInt(factor)
            NonNegativeInterval.reduceBigInt(newNumerator, this.denominator)
        }
    }

    /** Multiplication operation with Long.
      *
      * @param factor
      *   The Long to multiply by
      * @return
      *   The product as a reduced NonNegativeInterval
      * @throws IllegalArgumentException
      *   if factor is negative
      */
    def *(factor: Long): NonNegativeInterval = {
        require(factor >= 0, "Factor must be non-negative")
        if factor == 0 then {
            NonNegativeInterval.zero
        } else {
            val newNumerator = this.numerator * BigInt(factor)
            NonNegativeInterval.reduceBigInt(newNumerator, this.denominator)
        }
    }

    /** Addition operation.
      *
      * @param other
      *   The other NonNegativeInterval to add
      * @return
      *   The sum as a reduced NonNegativeInterval
      */
    def +(other: NonNegativeInterval): NonNegativeInterval = {
        val newNumerator = this.numerator * other.denominator + other.numerator * this.denominator
        val newDenominator = this.denominator * other.denominator
        NonNegativeInterval.reduceBigInt(newNumerator, newDenominator)
    }

    /** Multiplication operation.
      *
      * @param other
      *   The other NonNegativeInterval to multiply
      * @return
      *   The product as a reduced NonNegativeInterval
      */
    def *(other: NonNegativeInterval): NonNegativeInterval = {
        val newNumerator = this.numerator * other.numerator
        val newDenominator = this.denominator * other.denominator
        NonNegativeInterval.reduceBigInt(newNumerator, newDenominator)
    }

    /** Division operation.
      *
      * @param other
      *   The other NonNegativeInterval to divide by
      * @return
      *   The quotient as a reduced NonNegativeInterval
      * @throws IllegalArgumentException
      *   if dividing by zero (other.numerator == 0)
      */
    def /(other: NonNegativeInterval): NonNegativeInterval = {
        require(other.numerator > 0, "Cannot divide by zero")
        val newNumerator = this.numerator * other.denominator
        val newDenominator = this.denominator * other.numerator
        NonNegativeInterval.reduceBigInt(newNumerator, newDenominator)
    }

    /** Less than comparison.
      *
      * @param other
      *   The other NonNegativeInterval to compare
      * @return
      *   true if this < other
      */
    def <(other: NonNegativeInterval): Boolean = {
        this.numerator * other.denominator < other.numerator * this.denominator
    }

    /** Less than or equal comparison.
      *
      * @param other
      *   The other NonNegativeInterval to compare
      * @return
      *   true if this <= other
      */
    def <=(other: NonNegativeInterval): Boolean = {
        this.numerator * other.denominator <= other.numerator * this.denominator
    }

    /** Greater than comparison.
      *
      * @param other
      *   The other NonNegativeInterval to compare
      * @return
      *   true if this > other
      */
    def >(other: NonNegativeInterval): Boolean = {
        this.numerator * other.denominator > other.numerator * this.denominator
    }

    /** Greater than or equal comparison.
      *
      * @param other
      *   The other NonNegativeInterval to compare
      * @return
      *   true if this >= other
      */
    def >=(other: NonNegativeInterval): Boolean = {
        this.numerator * other.denominator >= other.numerator * this.denominator
    }

    /** Ceiling operation - returns the smallest Long greater than or equal to this value.
      *
      * @return
      *   The ceiling as a Long
      * @throws ArithmeticException
      *   if the ceiling is above Long.MaxValue
      */
    def ceil: Long = {
        val (quotient, remainder) = numerator /% denominator
        (if remainder == 0 then quotient else quotient + 1).bigInteger.longValueExact
    }

    /** Floor operation - returns the largest Long less than or equal to this value.
      *
      * @return
      *   The floor as a Long
      * @throws ArithmeticException
      *   if the floor is above Long.MaxValue
      */
    def floor: Long = (numerator / denominator).bigInteger.longValueExact

    def toBigDecimal: BigDecimal = BigDecimal(numerator) / BigDecimal(denominator)

    /** Returns the nearest double to this fraction, rounding ties to even. */
    def toDouble: Double = RationalToDouble(numerator, denominator)
    def reduce: NonNegativeInterval = NonNegativeInterval.reduceBigInt(numerator, denominator)
}

object NonNegativeInterval {
    def apply(numerator: Long, denominator: Long): NonNegativeInterval =
        new NonNegativeInterval(numerator, denominator)

    def apply(numerator: BigInt, denominator: BigInt): NonNegativeInterval =
        new NonNegativeInterval(numerator, denominator)

    def unapply(x: NonNegativeInterval): Option[(BigInt, BigInt)] =
        if x eq null then None
        else Some((x.numerator, x.denominator))

    val zero: NonNegativeInterval = NonNegativeInterval(0L, 1L)

    def reduce(numerator: Long, denominator: Long): NonNegativeInterval =
        reduceBigInt(BigInt(numerator).abs, BigInt(denominator).abs)

    /** Reduces a fraction represented as BigInts to a NonNegativeInterval. The given terms may have
      * any size.
      *
      * @param numerator
      *   The numerator as BigInt
      * @param denominator
      *   The denominator as BigInt (must be positive)
      * @return
      *   A reduced NonNegativeInterval
      * @throws IllegalArgumentException
      *   if a reduced term is not below 2^64
      */
    def reduceBigInt(numerator: BigInt, denominator: BigInt): NonNegativeInterval = {
        require(numerator >= 0, "Numerator must be non-negative")
        require(denominator > 0, "Denominator must be positive")
        val gcdValue = numerator.gcd(denominator)
        NonNegativeInterval(numerator / gcdValue, denominator / gcdValue)
    }

    def apply(numerator: Long): NonNegativeInterval = {
        NonNegativeInterval(numerator, 1L)
    }

    /** Creates a NonNegativeInterval from a double value. Uses a precision of 1,000,000 for the
      * conversion.
      *
      * @param value
      *   A non-negative double
      * @return
      *   The corresponding NonNegativeInterval
      */
    def apply(value: Double, precision: Int = 6): NonNegativeInterval = {
        require(value >= 0, s"Value must be non-negative, got $value")
        require(precision >= 1 && precision <= 15, "Precision must be between 1 and 15")

        // Scale the double to an integer fraction
        val scale = math.pow(10, precision)
        val numerator = math.round(value * scale)
        val denominator = scale.toLong

        NonNegativeInterval(numerator, denominator)
    }

    given UpickleReadWriter[NonNegativeInterval] =
        upickleReadwriter[Double].bimap[NonNegativeInterval](
          interval => interval.toDouble,
          double => NonNegativeInterval(double)
        )

    /** CBOR Encoder for NonNegativeInterval. Encodes as a tagged array [numerator, denominator]
      * with tag 30.
      */
    given Encoder[NonNegativeInterval] = (w: Writer, value: NonNegativeInterval) =>
        w.writeTag(Tag.Other(30))
            .writeArrayOpen(2)
            .write(value.numerator)
            .write(value.denominator)
            .writeArrayClose()

    /** CBOR Decoder for NonNegativeInterval. Decodes from a tagged array [numerator, denominator]
      * with tag 30.
      *
      * It reads as the ledger does below protocol version 12, see [[LedgerDecoders]].
      */
    given Decoder[NonNegativeInterval] = Decoder(LedgerDecoders.conway.nonNegativeInterval.read(_))

    /** ToData instance for NonNegativeInterval. Encodes as array [numerator, denominator] in Plutus
      * Data. Note: The tag (30) is NOT included in the Plutus Data representation, only the array
      * structure.
      */
    given ToData[NonNegativeInterval] = (interval: NonNegativeInterval) => {
        // Reduced to lowest terms; see the note on UnitInterval's ToData. The ledger encodes a
        // GHC `Ratio`, which is always in lowest terms, so an unreduced pair never reaches a
        // script on chain. Only the Plutus encoding normalises; CBOR still round-trips exactly.
        val reduced = interval.reduce
        listData(
          BuiltinList.from(
            List(
              iData(reduced.numerator),
              iData(reduced.denominator)
            )
          )
        )
    }

    /** FromData instance for NonNegativeInterval. Decodes from array [numerator, denominator] in
      * Plutus Data. Note: The tag (30) is NOT included in the Plutus Data representation, only the
      * array structure.
      */
    given FromData[NonNegativeInterval] = (data: Data) => {
        val list = unListData(data)
        NonNegativeInterval(
          unIData(list.head),
          unIData(list.tail.head)
        )
    }
}
