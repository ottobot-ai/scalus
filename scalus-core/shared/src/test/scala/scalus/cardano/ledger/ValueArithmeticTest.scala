package scalus.cardano.ledger

import org.scalatest.funsuite.AnyFunSuite

/** `Coin` arithmetic throws on a `Long` overflow instead of wrapping; asset quantities are
  * unbounded, as in cardano-ledger (Mary/Value.hs).
  */
class ValueArithmeticTest extends AnyFunSuite {

    private val policy: PolicyId = ScriptHash.fromHex("0" * 56)
    private val name = AssetName.fromString("token")
    private def tokens(amount: BigInt): MultiAsset = MultiAsset.asset(policy, name, amount)

    test("coin arithmetic within the Long range is unchanged") {
        assert(Coin(2) + Coin(3) == Coin(5))
        assert(Coin(2) - Coin(3) == Coin(-1))
        assert(-Coin(7) == Coin(-7))
        assert(Coin.ada(2) == Coin(2_000_000))
    }

    test("coin arithmetic past the Long range is exact") {
        val two63 = Coin.fromBigInt(BigInt(2).pow(63))
        assert(Coin(Long.MaxValue) + Coin(1) == two63)
        assert(Coin(Long.MinValue) - Coin(1) == -two63 - Coin(1))
        assert(-Coin(Long.MinValue) == two63)
        assert(Coin.ada(Long.MaxValue).toBigInt == BigInt(Long.MaxValue) * 1_000_000)
    }

    test("multi-asset arithmetic within the Long range is unchanged") {
        assert(tokens(2) + tokens(3) == tokens(5))
        assert(tokens(2) - tokens(2) == MultiAsset.zero)
        assert(-tokens(7) == tokens(-7))
    }

    test("multi-asset arithmetic past the Long range is exact") {
        val two63 = BigInt(2).pow(63)
        assert(tokens(Long.MaxValue) + tokens(1) == tokens(two63))
        assert(tokens(Long.MinValue) - tokens(1) == tokens(-two63 - 1))
        assert(-tokens(Long.MinValue) == tokens(two63))
        assert(tokens(two63) - tokens(two63) == MultiAsset.zero)
        assert(!tokens(two63).isNegative && tokens(two63).negativeAssets.isEmpty)
    }

    test("the factories take maps of Long and of BigInt") {
        val longs = Map(name -> 5L)
        val wide = Map(name -> BigInt(5))
        assert(MultiAsset.fromPolicy(policy, longs) == tokens(5))
        assert(MultiAsset.fromPolicy(policy, wide) == tokens(5))
        assert(MultiAsset.fromAssets(Map(policy -> longs)) == tokens(5))
        assert(MultiAsset.from((policy, name, 5L)) == tokens(5))
        assert(Value.assets(Map(policy -> longs)) == Value(Coin.zero, tokens(5)))
        assert(Value.fromPolicy(policy, wide) == Value.fromPolicy(policy, longs))
    }

    test("value arithmetic past the Long range is exact") {
        val lovelace = Value.lovelace(Long.MaxValue) + Value.lovelace(1)
        assert(lovelace.coin.toBigInt == BigInt(2).pow(63))
        assert(lovelace - Value.lovelace(1) == Value.lovelace(Long.MaxValue))
        assert(
          Value.combine(Seq.fill(4)(Value(Coin.zero, tokens(1L << 62)))) ==
              Value(Coin.zero, tokens(BigInt(2).pow(64)))
        )
    }
}
