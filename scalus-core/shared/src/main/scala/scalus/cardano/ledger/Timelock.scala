package scalus.cardano.ledger

import io.bullet.borer.*
import org.typelevel.paiges.Doc
import scalus.json.Json
import scalus.serialization.cbor.{Cbor as ScalusCbor, NestedCbor}
import scalus.uplc.builtin.{platform, ByteString}
import scalus.utils.Pretty.{ctr, inParens, lit}
import scalus.utils.{Pretty, Style}

import scala.annotation.tailrec
import scala.util.hashing.MurmurHash3

/** The slot of a chain, which stays far below 2^63. A slot that a transaction states, in its
  * validity interval or in a native script, can be any `Word64`, and is a [[Word64]].
  */
type SlotNo = Long

/** ValidityInterval is a half-open interval: closed on bottom, open on top.
  *
  * [[None]] on bottom is negative infinity, [[None]] on top is positive infinity
  */
case class ValidityInterval(
    invalidBefore: Option[Word64],
    invalidHereafter: Option[Word64]
) {

    /** Whether the slot of a chain is in this interval */
    def contains(slot: SlotNo): Boolean = {
        val at = Word64.fromLong(slot)
        invalidBefore.forall(_.compareUnsigned(at) <= 0) &&
        invalidHereafter.forall(at.compareUnsigned(_) < 0)
    }
}

/** Cardano Timelock script
  *
  * Timelock scripts are used to enforce time-based constraints on transactions. Implemented
  * according to "A Formal Specification of the Cardano Ledger with a Native Multi-Asset
  * Implementation" specification.
  *
  * @see
  *   [evalTimelock](https://github.com/IntersectMBO/cardano-ledger/blob/d428f5bfcf60c9e0d9503f097175e61c968fefb9/eras/allegra/impl/src/Cardano/Ledger/Allegra/Scripts.hs#L346)
  */
enum Timelock:
    case Signature(keyHash: AddrKeyHash)
    case AllOf(scripts: IndexedSeq[Timelock])
    case AnyOf(scripts: IndexedSeq[Timelock])
    case MOf(m: Long, scripts: IndexedSeq[Timelock])
    case TimeStart(lockStart: Word64)
    case TimeExpire(lockExpire: Word64)

    /** Holds when `credential` is one of the guards of the transaction (`script_require_guard`,
      * Dijkstra, protocol version 12). It decodes only from protocol version 12.
      */
    case RequireGuard(credential: Credential)

    @transient lazy val scriptHash: ScriptHash = Hash(
      platform.blake2b_224(
        ByteString.unsafeFromArray(0 +: ScalusCbor.encode(this))
      )
    )

    /** The scripts that this one holds */
    private def held: IndexedSeq[Timelock] = this match
        case AllOf(scripts)  => scripts
        case AnyOf(scripts)  => scripts
        case MOf(_, scripts) => scripts
        case _               => IndexedSeq.empty

    /** Whether the two scripts are equal but for the scripts they hold, and hold as many */
    private def sameHead(other: Timelock): Boolean = (this, other) match
        case (AllOf(ones), AllOf(others))               => ones.size == others.size
        case (AnyOf(ones), AnyOf(others))               => ones.size == others.size
        case (MOf(m, ones), MOf(n, others))             => m == n && ones.size == others.size
        case (Signature(one), Signature(another))       => one == another
        case (TimeStart(one), TimeStart(another))       => one == another
        case (TimeExpire(one), TimeExpire(another))     => one == another
        case (RequireGuard(one), RequireGuard(another)) => one == another
        case _                                          => false

    // Scripts nest as deep as a transaction allows, so equality, the hash code and the text visit
    // what a script holds with `Timelock.inOrder` and `Timelock.print` rather than by recursion, as
    // those of a case class would.

    final override def equals(other: Any): Boolean = other match
        case that: Timelock =>
            // while the scripts so far have the same heads, both sides are at the same place
            (this eq that) ||
            Timelock.inOrder(this).zip(Timelock.inOrder(that)).forall(_.sameHead(_))
        case _ => false

    final override def hashCode: Int = {
        val hash = Timelock.inOrder(this).foldLeft(Timelock.hashSeed) { (hash, script) =>
            val head = script match
                case Signature(keyHash)       => keyHash.hashCode
                case MOf(m, scripts)          => 31 * m.hashCode + scripts.size
                case TimeStart(slot)          => slot.hashCode
                case TimeExpire(slot)         => slot.hashCode
                case RequireGuard(credential) => credential.hashCode
                case AllOf(scripts)           => scripts.size
                case AnyOf(scripts)           => scripts.size
            MurmurHash3.mix(MurmurHash3.mix(hash, script.ordinal), head)
        }
        MurmurHash3.finalizeHash(hash, 0)
    }

    /** The text of a case class */
    final override def toString: String = {
        def text(seq: IndexedSeq[Timelock]) = seq.empty.toString.stripSuffix(")")
        Timelock.print(this, ", ") {
            case AllOf(scripts)           => (s"AllOf(${text(scripts)}", "))")
            case AnyOf(scripts)           => (s"AnyOf(${text(scripts)}", "))")
            case MOf(m, scripts)          => (s"MOf($m,${text(scripts)}", "))")
            case Signature(keyHash)       => (s"Signature($keyHash)", "")
            case TimeStart(slot)          => (s"TimeStart($slot)", "")
            case TimeExpire(slot)         => (s"TimeExpire($slot)", "")
            case RequireGuard(credential) => (s"RequireGuard($credential)", "")
        }
    }

    // String representation of Timelock
    lazy val show: String = Timelock.print(this, " ") {
        case Timelock.TimeStart(i)             => (s"(Start >= $i)", "")
        case Timelock.TimeExpire(i)            => (s"(Expire < $i)", "")
        case Timelock.AllOf(_)                 => ("(AllOf ", ")")
        case Timelock.AnyOf(_)                 => ("(AnyOf ", ")")
        case Timelock.MOf(m, _)                => (s"(MOf $m ", ")")
        case Timelock.Signature(hash)          => (s"(Signature $hash)", "")
        case Timelock.RequireGuard(credential) => (s"(Guard $credential)", "")
    }

    /** Evaluates a Timelock script against a set of validator keys and a validity interval, as in a
      * transaction without guards: a [[Timelock.RequireGuard]] does not hold.
      *
      * @param validatorKeys
      *   Set of validator key hashes
      * @param interval
      *   The transaction validity interval
      * @return
      *   true if the script evaluates to true, false otherwise
      */
    def evaluate(
        validatorKeys: Set[AddrKeyHash],
        interval: ValidityInterval
    ): Boolean = evaluate(validatorKeys, interval, Set.empty)

    /** Evaluates a Timelock script as [[evaluate]] of two arguments, in a transaction with `guards`
      * (`evalDijkstraNativeScript` in Dijkstra/Scripts.hs).
      *
      * @param validatorKeys
      *   Set of validator key hashes
      * @param interval
      *   The transaction validity interval
      * @param guards
      *   The guards of the transaction, key 14 of its body: a [[Timelock.RequireGuard]] holds when
      *   its credential is one of them. Below protocol version 12 it must be empty.
      * @return
      *   true if the script evaluates to true, false otherwise
      */
    def evaluate(
        validatorKeys: Set[AddrKeyHash],
        interval: ValidityInterval,
        guards: Set[Credential]
    ): Boolean = {
        // As in the ledger, evaluation stops as soon as the result is known. The scripts that are
        // open are on the heap, however deep they nest.
        def check(script: Timelock): Boolean | Timelock.Counting = script match
            case Timelock.Signature(keyHash) => validatorKeys.contains(keyHash)
            case Timelock.AllOf(scripts)     => Timelock.Counting(scripts, scripts.size)
            case Timelock.AnyOf(scripts)     => Timelock.Counting(scripts, 1)
            // `m` may be negative, and then the script holds
            case Timelock.MOf(m, scripts) => Timelock.Counting(scripts, m)
            case Timelock.TimeStart(lockStart) =>
                Timelock.lteNegInfty(lockStart, interval.invalidBefore)
            case Timelock.TimeExpire(lockExpire) =>
                Timelock.ltePosInfty(interval.invalidHereafter, lockExpire)
            case Timelock.RequireGuard(credential) => guards.contains(credential)

        @tailrec
        def loop(innermost: Timelock.Counting, outer: List[Timelock.Counting]): Boolean =
            if innermost.isDone then
                outer match
                    case Nil => innermost.isValid
                    case next :: rest =>
                        next.add(innermost.isValid)
                        loop(next, rest)
            else
                check(innermost.next()) match
                    case valid: Boolean =>
                        innermost.add(valid)
                        loop(innermost, outer)
                    case open: Timelock.Counting => loop(open, innermost :: outer)

        check(this) match
            case valid: Boolean          => valid
            case open: Timelock.Counting => loop(open, Nil)
    }

    def toCbor: Array[Byte] = ScalusCbor.encode(this)

// Companion object with factory methods
object Timelock:

    /** A script that holds others, while it is evaluated. It asks for `needed` of `scripts` to
      * hold: `AllOf` for all, `AnyOf` for one.
      */
    private final class Counting(scripts: IndexedSeq[Timelock], private var needed: Long) {
        private var index = 0
        def isValid: Boolean = needed <= 0
        def isDone: Boolean = isValid || needed > scripts.size - index
        def next(): Timelock = { index += 1; scripts(index - 1) }
        def add(valid: Boolean): Unit = if valid then needed -= 1
    }

    /** `outermost` and all the scripts it holds, each before those that it holds. The scripts that
      * are still to visit are on the heap.
      */
    private def inOrder(outermost: Timelock): Iterator[Timelock] = new Iterator[Timelock] {
        private var remaining = outermost :: Nil
        def hasNext: Boolean = remaining.nonEmpty
        def next(): Timelock = remaining match
            case script :: rest =>
                remaining = script.held.foldRight(rest)(_ :: _)
                script
            case Nil => Iterator.empty.next()
    }

    /** The text of `outermost`: `around` gives what is before and after the scripts that a script
      * holds, and `separator` is between them.
      */
    private def print(outermost: Timelock, separator: String)(
        around: Timelock => (String, String)
    ): String = {
        val text = new StringBuilder
        // what is still to print, the next part first
        var parts: List[Timelock | String] = outermost :: Nil
        while parts.nonEmpty do
            val part = parts.head
            parts = parts.tail
            part match
                case string: String => text ++= string
                case script: Timelock =>
                    val (before, after) = around(script)
                    text ++= before
                    val rest = if after.isEmpty then parts else after :: parts
                    parts = script.held.indices.foldRight(rest) { (i, rest) =>
                        val held = script.held(i) :: rest
                        if i == 0 then held else separator :: held
                    }
        text.result()
    }

    private val hashSeed: Int = "Timelock".hashCode

    /** Timelock encoder, based on the Haskell code, which uses sum types with tags.
      *
      * It does not recurse over the scripts of `AllOf`, `AnyOf` and `MOf`: it keeps the lists of
      * scripts it has opened on the heap (`NestedCbor.writeNested`), so how deep it writes does not
      * depend on the stack of the thread that writes. A list of scripts is written as borer writes
      * an `IndexedSeq`.
      */
    given Encoder[Timelock] = Encoder((w, value) => NestedCbor.writeNested(w, value)(head(w, _)))

    /** Writes `script` without the scripts it holds, and returns those, or null. */
    private def head(w: Writer, script: Timelock): NestedCbor.Held[Timelock] | Null = {
        // opens the list of `scripts`, which are written next
        def holding(scripts: IndexedSeq[Timelock]): NestedCbor.Held[Timelock] = {
            w.writeArrayOpen(scripts.size)
            NestedCbor.Held(scripts.iterator, true)
        }

        script match
            case Timelock.Signature(hash) =>
                w.writeArrayHeader(2)
                    .write(0) // Tag for Signature
                    .write(hash)
                null

            case Timelock.AllOf(scripts) =>
                w.writeArrayHeader(2)
                    .write(1) // Tag for AllOf
                holding(scripts)

            case Timelock.AnyOf(scripts) =>
                w.writeArrayHeader(2)
                    .write(2) // Tag for AnyOf
                holding(scripts)

            case Timelock.MOf(m, scripts) =>
                w.writeArrayHeader(3)
                    .write(3) // Tag for MOfN
                    .write(m)
                holding(scripts)

            case Timelock.TimeStart(slot) =>
                w.writeArrayHeader(2)
                    .write(4) // Tag for TimeStart
                    .write(slot)
                null

            case Timelock.TimeExpire(slot) =>
                w.writeArrayHeader(2)
                    .write(5) // Tag for TimeExpire
                    .write(slot)
                null

            case Timelock.RequireGuard(credential) =>
                w.writeArrayHeader(2)
                    .write(6) // Tag for RequireGuard
                    .write(credential)
                null
    }

    /** Reads a definite- or indefinite-length array, as `decodeRecordSum` in cardano-ledger. The
      * nested lists accept both too, as `decodeStrictSeq`. A definite-length array must hold
      * exactly the fields of its constructor, tag included: 3 for `MOf`, 2 for the others, as
      * `matchSize` checks.
      *
      * The decoder does not recurse over the scripts of `AllOf`, `AnyOf` and `MOf`: it keeps those
      * it has opened on the heap (`NestedCbor`), so how deep it reads does not depend on the stack
      * of the thread that reads. As in the ledger, only the size of the input bounds the nesting.
      *
      * [[Timelock.RequireGuard]], tag 6, decodes only from protocol version 12, as the Dijkstra
      * native script; below 12 tag 6 fails, as in the `Timelock` of Allegra to Conway.
      */
    given decoder(using ProtocolVersion): Decoder[Timelock] = Decoder(readTimelock(_))

    /** The given decoder of Scalus 1.5, kept under its name for compiled code. It reads at protocol
      * version 9.
      */
    @deprecated("use Timelock.decoder, which takes the protocol version", "1.5.0")
    def given_Decoder_Timelock: Decoder[Timelock] = decoder(using ProtocolVersion.conwayPV)

    private def readTimelock(r: Reader)(using ProtocolVersion): Timelock = {
        readScript(r) match
            case script: Timelock  => script
            case open: OpenScripts => NestedCbor.readNested(open, r)(readScript(r))
    }

    /** A script of scripts, `AllOf`, `AnyOf` or `MOf`, whose list of scripts is being read: the
      * size of its array, or -1 if indefinite; the script it makes of its list; the scripts read so
      * far; and how many are still to read, or -1 for an indefinite list.
      */
    private final class OpenScripts(
        size: Long,
        make: IndexedSeq[Timelock] => Timelock,
        private var remaining: Int
    ) extends NestedCbor.Open[Timelock] {
        // as borer reads an `IndexedSeq`
        private val scripts = IndexedSeq.newBuilder[Timelock]

        def isComplete(r: Reader): Boolean = NestedCbor.isEnd(r, remaining)

        def add(script: Timelock): Unit = {
            scripts += script
            if remaining > 0 then remaining -= 1
        }

        /** The script, once its list is read, with its array closed. */
        def close(r: Reader): Timelock = closed(r, size, make(scripts.result()))
    }

    /** Reads a script that holds no other, or opens one that does. */
    private def readScript(r: Reader)(using
        pv: ProtocolVersion
    ): Timelock | OpenScripts = {
        val size = if r.tryReadArrayStart() then -1L else r.readArrayHeader()
        def holding(make: IndexedSeq[Timelock] => Timelock): OpenScripts =
            openScripts(r, size, make)

        r.readInt() match {
            case 0 => // Signature
                LedgerStrings.requireDefinite(r)
                closed(r, size, Timelock.Signature(r.read[AddrKeyHash]()))

            case 1 => // AllOf
                holding(Timelock.AllOf(_))

            case 2 => // AnyOf
                holding(Timelock.AnyOf(_))

            case 3 => // MOfN
                val m = r.readLong()
                holding(Timelock.MOf(m, _))

            case 4 => // TimeStart
                closed(r, size, Timelock.TimeStart(r.read[Word64]()))

            case 5 => // TimeExpire
                closed(r, size, Timelock.TimeExpire(r.read[Word64]()))

            case 6 if pv >= ProtocolVersion.dijkstraPV => // RequireGuard
                closed(r, size, Timelock.RequireGuard(r.read[Credential]()))

            case tag =>
                r.validationFailure(s"Invalid Timelock tag: $tag")
        }
    }

    /** Opens the list of scripts of a script whose array has `size` fields, or -1 if indefinite.
      * The list is read as borer reads an `IndexedSeq`, definite or indefinite.
      */
    private def openScripts(
        r: Reader,
        size: Long,
        make: IndexedSeq[Timelock] => Timelock
    ): OpenScripts = {
        if r.hasArrayHeader then
            OpenScripts(size, make, NestedCbor.definite(r, r.readArrayHeader(), "Iterable"))
        else if r.tryReadArrayStart() then OpenScripts(size, make, -1)
        else r.unexpectedDataItem(expected = "Array for deserializing an Iterable instance")
    }

    /** `script`, whose fields are read from an array of `size` fields, or -1 if indefinite: closes
      * the array, which must hold exactly the fields of the script's constructor.
      */
    private def closed(r: Reader, size: Long, script: Timelock): Timelock = {
        r.readArrayClose(size < 0, script)
        val expected = script match
            case _: Timelock.MOf => 3L
            case _               => 2L
        if size >= 0 && size != expected then
            r.validationFailure(s"Timelock array of size $size, expected $expected")
        else script
    }

    /** Reads a Timelock script from a CBOR encoded byte array, as the ledger reads one at
      * `protocolVersion`.
      *
      * @param cbor
      *   The CBOR encoded byte array
      * @return
      *   The Timelock script
      */
    def fromCbor(cbor: Array[Byte], protocolVersion: ProtocolVersion): Timelock =
        ScalusCbor.decode(cbor)(using decoder(using protocolVersion))

    /** Reads a Timelock script from a CBOR encoded byte array, as at protocol version 9. */
    @deprecated("use fromCbor(cbor, protocolVersion)", "1.5.0")
    def fromCbor(cbor: Array[Byte]): Timelock = fromCbor(cbor, ProtocolVersion.conwayPV)

    // Helper method to check if a slot is in a validity interval
    def inInterval(slot: SlotNo, interval: ValidityInterval): Boolean = interval.contains(slot)

    /** Checks if less-than-equal comparison holds where Nothing is negative infinity
      * @return
      *   true if i <= j, false if i > j or j is SNothing
      */
    def lteNegInfty(i: Word64, j: Option[Word64]): Boolean = j match
        case None    => false // i > -∞
        case Some(j) => i.compareUnsigned(j) <= 0

    /** Checks if less-than-equal comparison holds where Nothing is positive infinity
      * @return
      *   true if i <= j, false if i > j or i is SNothing
      */
    def ltePosInfty(i: Option[Word64], j: Word64): Boolean = i match
        case None    => false // ∞ > j
        case Some(i) => i.compareUnsigned(j) <= 0

    /** The greatest number up to which a `Double`, which `ujson` holds, keeps every integer */
    private val maxExactDouble = 1L << 53

    /** A slot as a JSON number, or above 2^53 as a string, because `ujson` rounds such a number */
    private def slotJson(slot: Word64): ujson.Value =
        if slot.isLargeUnsigned || slot.toLong > maxExactDouble then ujson.Str(slot.toString)
        else ujson.Num(slot.toLong.toDouble)

    /** Reads what [[slotJson]] writes. A JSON number above 2^53 is already rounded. */
    private def slotOf(json: ujson.Value): Word64 = json match
        case ujson.Str(digits) => Word64.fromUnsignedString(digits)
        case number            => Word64.fromBigInteger(BigDecimal(number.num).toBigInt.bigInteger)

    /** The count of an "at least" script, as [[slotJson]] writes a slot */
    private def countJson(count: Long): ujson.Value =
        if count.abs > maxExactDouble || count == Long.MinValue then ujson.Str(count.toString)
        else ujson.Num(count.toDouble)

    private def countOf(json: ujson.Value): Long = json match
        case ujson.Str(digits) => digits.toLong
        case number            => number.num.toLong

    /** ReadWriter for Timelock in Blockfrost JSON format.
      *
      * Blockfrost uses the following JSON format for native scripts:
      *   - sig: `{"type": "sig", "keyHash": "..."}`
      *   - all: `{"type": "all", "scripts": [...]}`
      *   - any: `{"type": "any", "scripts": [...]}`
      *   - atLeast: `{"type": "atLeast", "required": n, "scripts": [...]}`
      *   - after: `{"type": "after", "slot": n}`
      *   - before: `{"type": "before", "slot": n}`
      *
      * A slot or an `n` above 2^53 is written as a string.
      */
    given blockfrostReadWriter: upickle.default.ReadWriter[Timelock] = {
        import upickle.default.*
        given upickle.default.ReadWriter[Timelock] = blockfrostReadWriter

        readwriter[ujson.Value].bimap(
          {
              case Timelock.Signature(keyHash) =>
                  ujson.Obj("type" -> "sig", "keyHash" -> keyHash.toHex)
              case Timelock.AllOf(scripts) =>
                  ujson.Obj("type" -> "all", "scripts" -> ujson.Arr.from(scripts.map(writeJs)))
              case Timelock.AnyOf(scripts) =>
                  ujson.Obj("type" -> "any", "scripts" -> ujson.Arr.from(scripts.map(writeJs)))
              case Timelock.MOf(m, scripts) =>
                  ujson.Obj(
                    "type" -> "atLeast",
                    "required" -> countJson(m),
                    "scripts" -> ujson.Arr.from(scripts.map(writeJs))
                  )
              case Timelock.TimeStart(slot) =>
                  ujson.Obj("type" -> "after", "slot" -> slotJson(slot))
              case Timelock.TimeExpire(slot) =>
                  ujson.Obj("type" -> "before", "slot" -> slotJson(slot))
              case Timelock.RequireGuard(_) =>
                  throw IllegalArgumentException(
                    "Blockfrost JSON has no form for a RequireGuard native script"
                  )
          },
          json => {
              val scriptType = json("type").str
              scriptType match {
                  case "sig" =>
                      Timelock.Signature(Hash(ByteString.fromHex(json("keyHash").str)))
                  case "all" =>
                      Timelock.AllOf(json("scripts").arr.map(read[Timelock](_)).toIndexedSeq)
                  case "any" =>
                      Timelock.AnyOf(json("scripts").arr.map(read[Timelock](_)).toIndexedSeq)
                  case "atLeast" =>
                      Timelock.MOf(
                        countOf(json("required")),
                        json("scripts").arr.map(read[Timelock](_)).toIndexedSeq
                      )
                  case "after" =>
                      Timelock.TimeStart(slotOf(json("slot")))
                  case "before" =>
                      Timelock.TimeExpire(slotOf(json("slot")))
                  case other =>
                      throw new RuntimeException(s"Unknown timelock script type: $other")
              }
          }
        )
    }

    /** Parses a Timelock script from Blockfrost JSON string.
      *
      * @param json
      *   the JSON string representing the script
      * @return
      *   the Timelock script
      */
    def fromBlockfrostJson(json: String): Timelock =
        upickle.default.read[Timelock](json)

    /** Parses a Timelock script from the JSON of Ogmios.
      *
      * Ogmios uses the following JSON format for native scripts:
      *   - signature: `{"clause": "signature", "from": "<key hash>"}`
      *   - all: `{"clause": "all", "from": [...]}`
      *   - any: `{"clause": "any", "from": [...]}`
      *   - some: `{"clause": "some", "atLeast": n, "from": [...]}`
      *   - after: `{"clause": "after", "slot": n}`
      *   - before: `{"clause": "before", "slot": n}`
      *
      * @throws IllegalArgumentException
      *   if a clause is unknown
      */
    def fromOgmiosJson(json: String): Timelock = readOgmios(Json.read(json))

    /** [[fromOgmiosJson]] for a JSON tree that the caller already parsed. */
    private[cardano] def readOgmios(clause: Json): Timelock = {
        def scripts = clause("from").arr.map(readOgmios).toIndexedSeq
        def slot = slotOf(clause)
        clause("clause").str match
            case "signature" => Signature(Hash(ByteString.fromHex(clause("from").str)))
            case "all"       => AllOf(scripts)
            case "any"       => AnyOf(scripts)
            case "some"      => MOf(clause("atLeast").num.toLongExact, scripts)
            case "before"    => TimeExpire(slot)
            case "after"     => TimeStart(slot)
            case other => throw IllegalArgumentException(s"unknown native script clause: $other")
    }

    /** Reads a Timelock script from the JSON tree of Blockfrost, in the format of
      * [[blockfrostReadWriter]]. It keeps every number exact, where `ujson` holds a `Double`.
      */
    private[cardano] def readBlockfrost(json: Json): Timelock = {
        def scripts = json("scripts").arr.map(readBlockfrost).toIndexedSeq
        json("type").str match
            case "sig"     => Signature(Hash(ByteString.fromHex(json("keyHash").str)))
            case "all"     => AllOf(scripts)
            case "any"     => AnyOf(scripts)
            case "atLeast" => MOf(json("required").num.toLongExact, scripts)
            case "after"   => TimeStart(slotOf(json))
            case "before"  => TimeExpire(slotOf(json))
            case other     => throw IllegalArgumentException(s"unknown native script type: $other")
    }

    private def slotOf(clause: Json): Word64 =
        Word64.fromBigInteger(clause("slot").num.bigDecimal.toBigIntegerExact)

    import Doc.*

    /** Pretty prints Timelock scripts in a readable format */
    given Pretty[Timelock] with
        // paiges recurses over the documents it makes, so a script that nests deeper than any for a
        // reader to see is on one line
        def pretty(a: Timelock, style: Style): Doc =
            if isShallow(a) then nested(a, style)
            else
                text(print(a, ", ") {
                    case Timelock.AllOf(_)  => ("AllOf(", ")")
                    case Timelock.AnyOf(_)  => ("AnyOf(", ")")
                    case Timelock.MOf(m, _) => (s"MOf($m, ", ")")
                    case other => (nested(other, Style.Normal).render(Int.MaxValue), "")
                })

        /** Whether the script nests at most 32 levels */
        private def isShallow(script: Timelock): Boolean =
            Iterator.iterate(IndexedSeq(script))(_.flatMap(_.held)).drop(32).next().isEmpty

        private def nested(a: Timelock, style: Style): Doc = a match
            case Timelock.TimeStart(slot) =>
                ctr("TimeStart", style) + inParens(lit(str(slot), style))
            case Timelock.TimeExpire(slot) =>
                ctr("TimeExpire", style) + inParens(lit(str(slot), style))
            case Timelock.AllOf(scripts) =>
                val docs = scripts.map(s => nested(s, style)).toList
                (ctr("AllOf", style) + inParens(fill(comma + space, docs))).grouped
            case Timelock.AnyOf(scripts) =>
                val docs = scripts.map(s => nested(s, style)).toList
                (ctr("AnyOf", style) + inParens(fill(comma + space, docs))).grouped
            case Timelock.MOf(m, scripts) =>
                val docs = scripts.map(s => nested(s, style)).toList
                val inner = lit(str(m), style) + comma + space + fill(comma + space, docs)
                (ctr("MOf", style) + inParens(inner)).grouped
            case Timelock.Signature(hash) =>
                ctr("Signature", style) + inParens(Pretty[AddrKeyHash].pretty(hash, style))
            case Timelock.RequireGuard(credential) =>
                ctr("RequireGuard", style) + inParens(Pretty[Credential].pretty(credential, style))
