package scalus.cardano.ledger

import cats.kernel.CommutativeGroup
import io.bullet.borer.{Codec, DataItem, Decoder, Encoder}
import org.typelevel.paiges.Doc
import scalus.uplc.builtin.{Data, FromData, ToData}
import scalus.uplc.builtin.Builtins.{iData, unIData}
import scalus.utils.{Pretty, Style}
import upickle.default.{readwriter, ReadWriter as UpickleReadWriter}

import java.math.BigInteger
import scala.annotation.targetName

/** Represents an amount of Cardano's native currency (ADA), in lovelace.
  *
  * [[toBigInt]] gives the amount. [[value]] gives it as a `Long`, and throws when the amount does
  * not fit in one.
  *
  * As in the ledger, a coin is an integer without a bound (cardano-ledger-core, Coin.hs), and
  * arithmetic is exact. Only on the wire it has a range: a coin is there a `Word64`, from 0 to 2^64 -
  * 1, and the CBOR decoder fails outside of it. Balancing and `Value` arithmetic produce transient
  * negative differences.
  *
  * An amount that fits in a `Long` is held as one. Two coins are equal when their amounts are.
  */
final class Coin private (
    /** The amount, when `large` is null */
    private val small: Long,
    /** The amount when it does not fit in a `Long`, else null */
    private val large: BigInteger | Null
) extends Serializable {

    def this(value: Long) = this(value, null)

    /** The amount in lovelace, exact whatever its size */
    def toBigInt: BigInt = large match
        case null          => BigInt(small)
        case i: BigInteger => BigInt(i)

    /** The amount in lovelace as a `Long`.
      *
      * It throws for an amount outside the range of a `Long`, which a transaction can hold: read an
      * amount that comes from a transaction or from the ledger's state with [[toBigInt]].
      *
      * @throws ArithmeticException
      *   if the amount does not fit in a `Long`
      */
    def value: Long =
        if large == null then small
        else throw new ArithmeticException(s"The amount $toBigInt does not fit in a Long")

    /** Add another coin amount */
    @targetName("plus")
    infix def +(other: Coin): Coin = {
        val sum = small + other.small
        // the sum overflows when both amounts have the sign that the sum does not have
        if large == null && other.large == null && ((small ^ sum) & (other.small ^ sum)) >= 0 then
            new Coin(sum)
        else Coin.of(toBigInteger.add(other.toBigInteger))
    }

    /** Subtract another coin amount */
    @targetName("minus")
    infix def -(other: Coin): Coin = {
        val difference = small - other.small
        if large == null && other.large == null &&
            ((small ^ other.small) & (small ^ difference)) >= 0
        then new Coin(difference)
        else Coin.of(toBigInteger.subtract(other.toBigInteger))
    }

    @targetName("negate")
    def unary_- : Coin =
        if large == null && small != Long.MinValue then new Coin(-small)
        else Coin.of(toBigInteger.negate())

    /** This amount `factor` times */
    @targetName("times")
    infix def *(factor: Long): Coin =
        Coin.of(toBigInteger.multiply(BigInteger.valueOf(factor)))

    /** -1, 0 or 1 as the amount is negative, zero or positive */
    def signum: Int = large match
        case null          => java.lang.Long.signum(small)
        case i: BigInteger => i.signum

    def isZero: Boolean = signum == 0
    def nonZero: Boolean = signum != 0

    def compare(other: Coin): Int =
        if large == null && other.large == null then java.lang.Long.compare(small, other.small)
        else toBigInteger.compareTo(other.toBigInteger)

    infix def >(other: Coin): Boolean = compare(other) > 0
    infix def >=(other: Coin): Boolean = compare(other) >= 0
    infix def <(other: Coin): Boolean = compare(other) < 0
    infix def <=(other: Coin): Boolean = compare(other) <= 0

    infix def min(other: Coin): Coin = if this <= other then this else other
    infix def max(other: Coin): Coin = if this >= other then this else other

    override def equals(that: Any): Boolean = that match
        case other: Coin => small == other.small && java.util.Objects.equals(large, other.large)
        case _           => false

    override def hashCode: Int = large match
        case null          => java.lang.Long.hashCode(small)
        case i: BigInteger => i.hashCode

    override def toString: String = s"Coin($toBigInt)"

    private def toBigInteger: BigInteger = large match
        case null          => BigInteger.valueOf(small)
        case i: BigInteger => i
}

object Coin {

    def apply(value: Long): Coin = new Coin(value)

    /** The coin of an amount of any size */
    def fromBigInt(lovelace: BigInt): Coin = of(lovelace.bigInteger)

    /** Every coin outside the range of a `Long` is made here, so that an amount has one
      * representation.
      */
    private def of(amount: BigInteger): Coin =
        if amount.bitLength < 64 then new Coin(amount.longValue) else new Coin(0L, amount)

    /** Zero coin value */
    val zero: Coin = Coin(0)

    /** Create lovelace amount from ADA amount, e.g. ada(2) = 2_000_000 lovelace */
    def ada(amount: Long): Coin = Coin(1_000_000L) * amount

    given Ordering[Coin] = _.compare(_)

    /** The ledger reads a coin with `decodeWord64` (cardano-ledger-core, Coin.hs), so it is from 0
      * to 2^64 - 1.
      */
    given Codec[Coin] = Codec(
      Encoder((w, coin) =>
          coin.large match
              case null          => w.writeLong(coin.small)
              case i: BigInteger => w.write(Word64.fromBigInteger(i))
      ),
      Decoder { r =>
          r.dataItem() match
              case DataItem.Int | DataItem.Long =>
                  val value = r.readLong()
                  if value < 0 then r.validationFailure(s"Coin must be non-negative, got $value")
                  Coin(value)
              case DataItem.OverLong =>
                  val amount = r.read[BigInteger]()
                  if amount.signum < 0 then
                      r.validationFailure(s"Coin must be non-negative, got $amount")
                  of(amount)
              case _ => r.unexpectedDataItem(expected = "Coin")
      }
    )

    given CommutativeGroup[Coin] with
        def combine(x: Coin, y: Coin): Coin = x + y
        def empty: Coin = Coin.zero
        def inverse(x: Coin): Coin = -x

    given ToData[Coin] = (coin: Coin) => iData(coin.toBigInt)
    given FromData[Coin] = (data: Data) => Coin.fromBigInt(unIData(data))

    /** JSON ReadWriter for Coin that handles both string-encoded ("12345") and numeric (12345) JSON
      * values. Blockfrost encodes lovelace amounts as strings because they can exceed JS
      * Number.MAX_SAFE_INTEGER.
      */
    given UpickleReadWriter[Coin] = readwriter[ujson.Value].bimap[Coin](
      c => ujson.Str(c.toBigInt.toString),
      {
          case ujson.Str(s) => Coin.fromBigInt(BigInt(s))
          case ujson.Num(n) => Coin.fromBigInt(BigDecimal(n).toBigInt)
          case v => throw upickle.core.Abort(s"Expected string or number for Coin, got: $v")
      }
    )

    /** Pretty prints Coin as ADA with 6 decimal places */
    given Pretty[Coin] with
        def pretty(a: Coin, style: Style): Doc =
            Pretty.lit(Doc.text(Pretty.formatAda(a)), style)
}
