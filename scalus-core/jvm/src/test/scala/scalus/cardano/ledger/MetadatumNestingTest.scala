package scalus.cardano.ledger

import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.serialization.cbor.Cbor
import scalus.uplc.test.SmallStack
import scalus.utils.Hex.{hexToBytes, toHex}

/** What is done with metadata does not depend on the stack of the thread, however deep it nests: a
  * transaction may hold about 16,000 levels.
  *
  * Where the JVM does not give a thread the small stack that is asked for, these tests still show
  * that deep metadata works; NestingStackTest says what the JVM gives.
  */
class MetadatumNestingTest extends AnyFunSuite, ScalaCheckPropertyChecks, ArbitraryInstances {

    private val depth = 16_000

    /** `depth` levels around the item `leaf` */
    private type Nested = (depth: Int, leaf: String) => String

    private val lists: Nested = (depth, leaf) => "81" * depth + leaf
    private val indefiniteLists: Nested = (depth, leaf) => "9f" * depth + leaf + "ff" * depth
    private val values: Nested = (depth, leaf) => "a100" * depth + leaf
    private val keys: Nested = (depth, leaf) => "a1" * depth + leaf + "00" * depth
    // a key next to a value in every map
    private val mixed: Nested = (depth, leaf) =>
        "a20002a1" * (depth / 2) + leaf + "0001" * (depth / 2)

    private val shapes: Seq[(String, Nested)] = Seq(
      "lists" -> lists,
      "indefinite lists" -> indefiniteLists,
      "maps in values" -> values,
      "maps in keys" -> keys,
      "maps in keys, with another entry" -> mixed
    )

    private def read(hex: String): Metadatum = Cbor.decode[Metadatum](hex.hexToBytes)

    /** Texts of the same hash */
    private val (one, other) = ("624161", "624242")

    test("metadata of 16,000 levels decodes and encodes on a small stack") {
        for (name, shape) <- shapes if name != "indefinite lists" do
            val hex = shape(depth, "00")
            val encoded = SmallStack.run(Cbor.encode(read(hex)).toHex)
            assert(encoded == hex, name)
        val indefinite = SmallStack.run(Cbor.encode(read(indefiniteLists(depth, "00"))).toHex)
        assert(indefinite == lists(depth, "00"))
    }

    test("metadata of 16,000 levels compares, hashes and prints on a small stack") {
        for (name, shape) <- shapes do
            SmallStack.run {
                val metadatum = read(shape(depth, one))
                val same = read(shape(depth, one))
                val different = read(shape(depth, other))
                assert(metadatum == same, name)
                assert(metadatum.hashCode == same.hashCode, name)
                // the hashes collide, and the values still differ
                assert(metadatum.hashCode == different.hashCode, name)
                assert(metadatum != different, name)
                assert(Set(metadatum, same, different).size == 2, name)
                assert(metadatum.toString == same.toString, name)
                assert(metadatum.toString.contains("Text(Aa)"), name)
                assert(metadatum.toString.length > depth, name)
            }
    }

    test("maps compare by their entries where their deep keys collide") {
        for (name, shape) <- shapes do
            val (a, b) = (shape(200, one), shape(200, other))
            val map = read(s"a2${a}01${b}02")
            assert(map == read(s"a2${b}02${a}01"), name)
            assert(map != read(s"a2${a}02${b}01"), name)
            assert(map != read(s"a1${a}01"), name)
            // of three keys that collide, two are in both maps
            val c = shape(200, "82" + one + "00")
            assert(read(s"a2${a}01${c}02") != read(s"a2${b}01${c}02"), name)
            // the later entry of a repeated key replaces the earlier one
            assert(read(s"a3${a}01${b}02${a}03") == read(s"a2${a}03${b}02"), name)
    }

    test("deep metadata differs in the order of a list, in its shape and in one entry") {
        def differ(left: String, right: String): Unit = {
            assert(read(left) != read(right))
            assert(read(right) != read(left))
        }
        val deep = lists(200, "00")
        differ(s"82${deep}01", s"8201$deep")
        differ(s"82${deep}00", s"81$deep")
        differ(lists(200, "80"), lists(200, "a0"))
        differ(lists(200, "00"), lists(201, "00"))
        differ(s"a2${deep}010002", s"a2${deep}010003")
        differ(s"a2${deep}010002", s"a2${deep}010102")
    }

    test("the equality without recursion is the one with it") {
        // both are the equality of the innermost values, whose levels compare by recursion
        def nest(metadatum: Metadatum, levels: Int, inKey: Boolean): Metadatum =
            (1 to levels).foldLeft(metadatum)((inner, level) =>
                if inKey && level % 2 == 0 then
                    Metadatum.Map(Map(inner -> Metadatum.Int(0), Metadatum.Int(0) -> inner))
                else Metadatum.List(Vector(inner, Metadatum.Int(level)))
            )
        forAll { (a: Metadatum, b: Metadatum) =>
            for inKey <- Seq(true, false) do
                assert(MetadatumNesting.equal(nest(a, 1, inKey), nest(b, 1, inKey)) == (a == b))
                val (deepA, deepB) = (nest(a, 70, false), nest(b, 70, false))
                assert((deepA == deepB) == (a == b))
                assert(deepA == nest(a, 70, false))
        }
    }

    test("metadata prints as before up to the levels that compare by recursion") {
        assert(
          read("82a10001a0").toString == "List(Vector(Map(Map(Int(0) -> Int(1))), Map(Map())))"
        )
        val levels = MetadatumNesting.recursiveLevels
        for depth <- Seq(1, levels - 1, levels, levels + 1, levels + 5) do
            assert(
              read(lists(depth, "00")).toString ==
                  "List(Vector(" * depth + "Int(0)" + "))" * depth
            )
            assert(
              read(values(depth, "00")).toString ==
                  "Map(Map(Int(0) -> " * depth + "Int(0)" + "))" * depth
            )
        val deep = lists(levels, "00")
        assert(read(s"82${deep}01").toString == s"List(Vector(${read(deep)}, Int(1)))")
        assert(
          read(s"a2${deep}010203").toString ==
              s"Map(Map(${read(deep)} -> Int(1), Int(2) -> Int(3)))"
        )
    }
}
