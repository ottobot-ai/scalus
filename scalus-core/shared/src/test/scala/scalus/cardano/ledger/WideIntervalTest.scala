package scalus.cardano.ledger

import io.bullet.borer.{Cbor, Encoder}
import org.scalatest.funsuite.AnyFunSuite
import scalus.uplc.builtin.ByteString

/** `UnitInterval` and `NonNegativeInterval` with terms up to 2^64 - 1. */
class WideIntervalTest extends AnyFunSuite {

    private val two63 = BigInt(2).pow(63)
    private val max = BigInt(2).pow(64) - 1
    private val maxLong = BigInt(Long.MaxValue)

    private def hex[A: Encoder](value: A): String =
        ByteString.fromArray(Cbor.encode(value).toByteArray).toHex

    test("each term is written as an unsigned integer") {
        assert(hex(UnitInterval(1, two63 - 1)) == "d81e82011b7fffffffffffffff")
        assert(hex(UnitInterval(1, two63)) == "d81e82011b8000000000000000")
        assert(hex(UnitInterval(two63, max)) == "d81e821b80000000000000001bffffffffffffffff")
        assert(hex(NonNegativeInterval(1, max)) == "d81e82011bffffffffffffffff")
        assert(hex(NonNegativeInterval(max, 1)) == "d81e821bffffffffffffffff01")
    }

    test("a term from 2^64 is refused, and one in a product that reduces is not") {
        assertThrows[IllegalArgumentException](UnitInterval(1, max + 1))
        assertThrows[IllegalArgumentException](NonNegativeInterval(max + 1, 1))
        assertThrows[IllegalArgumentException](NonNegativeInterval(max, 1) * 2)
        assert(NonNegativeInterval(max, 3) * NonNegativeInterval(3, max) == NonNegativeInterval(1L))
    }

    test("order and equality compare the exact fractions") {
        assert(NonNegativeInterval(max - 1, max) < NonNegativeInterval(max, max))
        assert(NonNegativeInterval(two63, 2) == NonNegativeInterval(two63 / 2, 1))
        assert(UnitInterval(two63 / 2, two63) == UnitInterval.half)
        assert(UnitInterval(two63 / 2, two63).hashCode == UnitInterval.half.hashCode)
    }

    test("floor and ceil are exact, and throw above Long.MaxValue") {
        val below = NonNegativeInterval(max - 1, 2)
        assert(below.floor == Long.MaxValue && below.ceil == Long.MaxValue)
        val between = NonNegativeInterval(max, 2)
        assert(between.floor == Long.MaxValue)
        assertThrows[ArithmeticException](between.ceil)
        val above = NonNegativeInterval(maxLong + 1, 1)
        assertThrows[ArithmeticException](above.floor)
        assertThrows[ArithmeticException](above.ceil)
        val small = NonNegativeInterval(1, max)
        assert(small.floor == 0 && small.ceil == 1)
    }
}
