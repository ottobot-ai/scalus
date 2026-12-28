package scalus.cardano.ledger

import org.scalacheck.{Arbitrary, Gen}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.serialization.cbor.Cbor
import scalus.uplc.builtin.Data.{fromData, toData}
import scalus.utils.Hex.{hexToBytes, toHex}
import scalus.utils.Pretty

import scala.util.Try

/** A coin is an unbounded integer in the ledger, and a `Word64` on the wire (cardano-ledger-core,
  * Coin.hs). Scalus holds one that fits in a `Long` as a `Long`, which must not show.
  */
class CoinTest extends AnyFunSuite, ScalaCheckPropertyChecks {

    private val two63 = BigInt(2).pow(63)
    private val two64 = BigInt(2).pow(64)

    /** Amounts of every size, many of them next to the bounds of a `Long` */
    private val amounts: Gen[BigInt] = {
        val near = Gen.choose(-3, 3).map(BigInt(_))
        Gen.oneOf(
          Arbitrary.arbitrary[Long].map(BigInt(_)),
          Arbitrary.arbitrary[BigInt],
          near,
          near.map(two63 + _),
          near.map(-two63 + _),
          near.map(two64 + _)
        )
    }

    test("arithmetic and comparison are those of the amounts") {
        forAll(amounts, amounts, minSuccessful(5000)) { (a, b) =>
            val (x, y) = (Coin.fromBigInt(a), Coin.fromBigInt(b))
            assert(x.toBigInt == a)
            assert((x + y).toBigInt == a + b)
            assert((x - y).toBigInt == a - b)
            assert((-x).toBigInt == -a)
            assert(x.compare(y).sign == a.compare(b).sign)
            assert((x < y) == (a < b) && (x <= y) == (a <= b))
            assert((x > y) == (a > b) && (x >= y) == (a >= b))
            assert((x min y).toBigInt == a.min(b) && (x max y).toBigInt == a.max(b))
            assert(x.signum == a.signum && x.isZero == (a == 0) && x.nonZero == (a != 0))
        }
        forAll(amounts, Arbitrary.arbitrary[Long]) { (a, n) =>
            assert((Coin.fromBigInt(a) * n).toBigInt == a * n)
        }
    }

    test("two coins are equal when their amounts are, however each was computed") {
        forAll(amounts, amounts, minSuccessful(5000)) { (a, b) =>
            val x = Coin.fromBigInt(a)
            // through an amount that may lie on the other side of the bounds of a Long
            val y = x + Coin.fromBigInt(b) - Coin.fromBigInt(b)
            assert(x == y && x.hashCode == y.hashCode && x.toString == y.toString)
            assert((x == Coin.fromBigInt(b)) == (a == b))
        }
    }

    test("value is the amount as a Long, and throws for one that does not fit") {
        for fits <- Seq(BigInt(0), two63 - 1, -two63) do
            assert(BigInt(Coin.fromBigInt(fits).value) == fits)
        for wide <- Seq(two63, -two63 - 1, two64) do
            assertThrows[ArithmeticException](Coin.fromBigInt(wide).value)
    }

    test("the amounts from 0 to 2^64 - 1 decode, and encode again") {
        for (hex, amount) <- Seq(
              "00" -> BigInt(0),
              "1b7fffffffffffffff" -> (two63 - 1),
              "1b8000000000000000" -> two63,
              "1bffffffffffffffff" -> (two64 - 1)
            )
        do
            assert(Cbor.decode[Coin](hex.hexToBytes) == Coin.fromBigInt(amount))
            assert(Cbor.encode(Coin.fromBigInt(amount)).toHex == hex)
    }

    test("other integers fail to decode, and a larger amount fails to encode") {
        // -1, -2^63, -2^63 - 1, -2^64, and 2^64 and 1 as big numbers
        val refused = Seq("20", "3b7fffffffffffffff", "3b8000000000000000", "3bffffffffffffffff") ++
            Seq("c249010000000000000000", "c24101")
        for hex <- refused do assert(Try(Cbor.decode[Coin](hex.hexToBytes)).isFailure, hex)
        assertThrows[IllegalArgumentException](Cbor.encode(Coin.fromBigInt(two64)))
    }

    test("Plutus data, JSON and text hold the exact amount") {
        forAll(amounts) { amount =>
            val coin = Coin.fromBigInt(amount)
            assert(fromData[Coin](coin.toData) == coin)
            assert(upickle.default.read[Coin](upickle.default.write(coin)) == coin)
        }
        val max = Coin.fromBigInt(two64 - 1)
        assert(Pretty.formatAda(max) == "18446744073709.551615")
        assert(Value(max).toString == "Value(18446744073709.551615 ADA)")
        assert(max.toString == "Coin(18446744073709551615)")
    }

    test("a JSON number is read as the integer of its text") {
        def read(json: String) = upickle.default.read[Coin](json)
        // a `Double` holds the first, and not the others
        for amount <- List(1L << 62, 4611686018427388000L, (1L << 53) + 1, Long.MaxValue) do
            assert(read(amount.toString) == Coin(amount))
        forAll(amounts)(amount => assert(read(amount.toString) == Coin.fromBigInt(amount)))
        assert(read("1.0") == Coin(1))
        assert(read("2e6") == Coin(2_000_000))
        for refused <- List("1.5", "1e1025", "1e999999999", "true", "[1]") do
            assert(Try(read(refused)).isFailure, refused)
        // the integer that a `Double` stands for
        assert(upickle.default.read[Coin](ujson.Num((1L << 62).toDouble)) == Coin(1L << 62))
    }
}
