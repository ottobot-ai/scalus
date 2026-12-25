package scalus.cardano.ledger

import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import scalus.cardano.ledger.ArbitraryInstances.TimelockGen
import scalus.uplc.builtin.{platform, ByteString}
import scalus.uplc.test.SmallStack
import scalus.utils.{Pretty, Style}

/** Every operation on a native script visits what it holds, however deep, on a small stack. A
  * transaction of 16,384 bytes holds about 5,400 levels.
  */
class TimelockNestingTest extends RawTransactionTest, ScalaCheckPropertyChecks {
    import Timelock.*

    private val levels = 20_000
    private val key = AddrKeyHash.fromByteString(ByteString.fromHex(keyHash))
    private val other = AddrKeyHash.fromByteString(ByteString.fromHex("06" * 28))
    private val always = ValidityInterval(None, None)

    private val nestings: Seq[(String, Timelock => Timelock)] = Seq(
      "all" -> (held => AllOf(Vector(held))),
      "any" -> (held => AnyOf(Vector(TimeStart(Word64.MaxValue), held))),
      "at least" -> (held => MOf(1, Vector(held, TimeStart(Word64.MaxValue)))),
      "mixed" -> (held => AllOf(Vector(TimeExpire(Word64.One), MOf(-1, Vector.empty), held)))
    )

    private def nested(nest: Timelock => Timelock, leaf: Timelock): Timelock =
        (1 to levels).foldLeft(leaf)((held, _) => nest(held))

    for (name, nest) <- nestings do {
        // built twice, so that no two parts are the same object
        lazy val script = nested(nest, Signature(key))
        lazy val again = nested(nest, Signature(key))
        lazy val different = nested(nest, Signature(other))

        test(s"$name: bytes and hash") {
            SmallStack.run {
                val bytes = script.toCbor
                val read = Timelock.fromCbor(bytes, ProtocolVersion.vanRossemPV)
                assert(read.toCbor.sameElements(bytes))
                assert(
                  read.scriptHash == platform.blake2b_224(
                    ByteString.unsafeFromArray(0.toByte +: bytes)
                  )
                )
                assert(Script.Native(read).scriptHash == read.scriptHash)
            }
        }

        test(s"$name: evaluation") {
            SmallStack.run {
                val interval = always.copy(invalidHereafter = Some(Word64.One))
                assert(script.evaluate(Set(key), interval))
                assert(!script.evaluate(Set(other), interval))
            }
        }

        test(s"$name: equality and hash code") {
            SmallStack.run {
                assert(script == again)
                assert(script.hashCode == again.hashCode)
                assert(Script.Native(script) == Script.Native(again))
                assert(script != different)
                assert(script != nest(script))
                assert(Set(script, again, different).size == 2)
            }
        }

        test(s"$name: text") {
            SmallStack.run {
                assert(script.toString.count(_ == ')') > 2 * levels)
                assert(script.show.count(_ == ')') > levels)
                assert(Script.Native(script).toString == s"Native($script)")
                val auxiliary = AuxiliaryData.AlonzoFormat(nativeScripts = Vector(script))
                assert(auxiliary.toString.contains(script.toString))
                assert(KeepRaw(script).toString.nonEmpty)
            }
        }

        test(s"$name: pretty printer") {
            SmallStack.run {
                assert(Pretty[Timelock].pretty(script, Style.Normal).render(100).nonEmpty)
            }
        }
    }

    /** The ids are those that cardano-ledger gives, which decodes each of these transactions. */
    test("transactions of 16,384 bytes with a script nested as deep as they hold") {
        def allOf(levels: Int) = "820181" * levels + s"8200581c$keyHash"
        val published = "8200" + allOf(5420)
        val output =
            s"81a300581d61${keyHash}010003d81859${f"${published.length / 2}%04x"}$published"
        val plain = "92d8a8a21be99be8f0c8b24fc284fb6f08faae52ba6f4970b79df023137d22b5"
        for
            version <- conwayVersions
            (fields, witnesses, auxiliaryData, id) <- Seq(
              (Map.empty, s"a10181${allOf(5434)}", "f6", plain),
              (Map.empty, "a0", s"82a081${allOf(5434)}", plain),
              (
                Map(1 -> output),
                "a0",
                "f6",
                "e66ae7dd91f13668f810f41e09e00984203f44b74d4a08d97ca19438842af841"
              )
            )
        do
            SmallStack.run {
                val decoded = decodeParts(fields, witnesses, true, auxiliaryData, version).get
                assert(decoded.id.toHex == id)
                assert(Transaction.fromCbor(decoded.toCbor)(using version) == decoded)
            }
    }

    test("the pretty printer writes a deep script as it does the parts of a shallow one") {
        def printed(levels: Int) = {
            val script = (1 to levels).foldLeft[Timelock](Signature(key)) { (held, _) =>
                MOf(1, Vector(AllOf(Vector(TimeStart(Word64.One), held))))
            }
            Pretty[Timelock].pretty(script, Style.Normal).render(100_000)
        }
        val signature = Pretty[Timelock].pretty(Signature(key), Style.Normal).render(100)
        for levels <- Seq(1, 15, 16, 17, 100) do
            val expected = "MOf(1, AllOf(TimeStart(1), " * levels + signature + "))" * levels
            assert(printed(levels) == expected)
    }

    /** What a case class computes, by recursion */
    private def evaluated(script: Timelock, keys: Set[AddrKeyHash], at: ValidityInterval): Boolean =
        script match
            case Signature(hash)     => keys.contains(hash)
            case AllOf(scripts)      => scripts.forall(evaluated(_, keys, at))
            case AnyOf(scripts)      => scripts.exists(evaluated(_, keys, at))
            case MOf(m, scripts)     => scripts.count(evaluated(_, keys, at)) >= m
            case TimeStart(slot)     => at.invalidBefore.exists(slot.compareUnsigned(_) <= 0)
            case TimeExpire(slot)    => at.invalidHereafter.exists(_.compareUnsigned(slot) <= 0)
            case RequireGuard(guard) => false

    private def text(script: Timelock): String = {
        def held(scripts: IndexedSeq[Timelock]) = scripts.map(text).mkString("Vector(", ", ", ")")
        script match
            case Signature(hash)     => s"Signature($hash)"
            case AllOf(scripts)      => s"AllOf(${held(scripts)})"
            case AnyOf(scripts)      => s"AnyOf(${held(scripts)})"
            case MOf(m, scripts)     => s"MOf($m,${held(scripts)})"
            case TimeStart(slot)     => s"TimeStart($slot)"
            case TimeExpire(slot)    => s"TimeExpire($slot)"
            case RequireGuard(guard) => s"RequireGuard($guard)"
    }

    private def keysOf(script: Timelock): Vector[AddrKeyHash] = script match
        case Signature(hash) => Vector(hash)
        case AllOf(scripts)  => scripts.toVector.flatMap(keysOf)
        case AnyOf(scripts)  => scripts.toVector.flatMap(keysOf)
        case MOf(_, scripts) => scripts.toVector.flatMap(keysOf)
        case _               => Vector.empty

    test("any script evaluates, prints and compares as by recursion") {
        forAll(TimelockGen.genDijkstraTimelock, TimelockGen.genDijkstraTimelock) { (one, another) =>
            val keys = keysOf(one)
            for some <- Seq(Set.empty, keys.toSet, keys.grouped(2).map(_.head).toSet) do
                assert(one.evaluate(some, always) == evaluated(one, some, always))
            val read = Timelock.fromCbor(one.toCbor, ProtocolVersion.dijkstraPV)
            assert(read == one && read.hashCode == one.hashCode)
            assert(read.toString == text(read))
            assert((one == another) == one.toCbor.sameElements(another.toCbor))
        }
    }

    test("scripts that differ in one place, or only in their nesting, are not equal") {
        val a = Signature(key)
        val b = Signature(other)
        val scripts = Seq[Timelock](
          a,
          b,
          AllOf(Vector.empty),
          AnyOf(Vector.empty),
          MOf(0, Vector.empty),
          MOf(1, Vector.empty),
          AllOf(Vector(a, b)),
          AllOf(Vector(b, a)),
          AllOf(Vector(a, AllOf(Vector(b)))),
          AllOf(Vector(AllOf(Vector(a)), b)),
          AllOf(Vector(AllOf(Vector(a, b)))),
          AllOf(Vector(AllOf(Vector.empty), a)),
          AllOf(Vector(AllOf(Vector(a)))),
          TimeStart(Word64.One),
          TimeExpire(Word64.One),
          RequireGuard(Credential.KeyHash(key))
        )
        for (one, i) <- scripts.zipWithIndex; (another, j) <- scripts.zipWithIndex do
            assert((one == another) == (i == j), s"$one, $another")
        assert(scripts.map(_.hashCode).distinct.size == scripts.size)
        assert(!AllOf(Vector.empty).equals("AllOf(Vector())"))
    }
}
