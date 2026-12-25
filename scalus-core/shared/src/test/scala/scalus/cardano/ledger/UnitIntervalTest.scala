package scalus.cardano.ledger

import io.bullet.borer.Cbor
import org.scalacheck.Gen
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.uplc.builtin.ByteString

/** `UnitInterval` compares by value, as the ledger's `BoundedRatio` does, and keeps its terms. */
class UnitIntervalTest extends AnyFunSuite with ScalaCheckPropertyChecks {

    test("5/100 equals 1/20, with equal hashes") {
        val a = UnitInterval(5, 100)
        val b = UnitInterval(1, 20)
        assert(a == b && b == a)
        assert(a.hashCode == b.hashCode)
        assert(Set(a, b).size == 1)
        assert(Map(a -> 1).get(b).contains(1))
        assert(UnitInterval(0, 7) == UnitInterval.zero)
        assert(UnitInterval(Long.MaxValue, Long.MaxValue) == UnitInterval.one)
        assert(a != UnitInterval(1, 21))
        assert(!a.equals(NonNegativeInterval(1, 20)))
    }

    test("intervals are equal exactly when their values are, and equal ones have equal hashes") {
        val term = Gen.frequency(9 -> Gen.choose(1L, 6L), 1 -> Gen.choose(1L, Long.MaxValue))
        val interval = Gen.zip(term, term).map((x, y) => UnitInterval(x min y, x max y))
        forAll(interval, interval) { (a, b) =>
            val sameValue =
                BigInt(a.numerator) * b.denominator == BigInt(b.numerator) * a.denominator
            assert((a == b) == sameValue)
            if sameValue then assert(a.hashCode == b.hashCode)
        }
    }

    test("5/100 decodes, encodes, copies and matches as 5/100") {
        val bytes = ByteString.fromHex("d81e82051864").bytes
        val decoded = Cbor.decode(bytes).to[UnitInterval].value
        assert(decoded.numerator == 5 && decoded.denominator == 100)
        assert(Cbor.encode(decoded).toByteArray.sameElements(bytes))
        assert(decoded.copy().denominator == 100)
        val UnitInterval(n, d) = decoded
        assert(n == 5 && d == 100)
    }
}
