package scalus.cardano.ledger

import scala.collection.{immutable, mutable}
import scala.collection.mutable.ArrayBuffer

/** The equality and the printing of metadata of any nesting. What they are in is kept on the heap,
  * so that they do not depend on the stack of the thread.
  */
private[ledger] object MetadatumNesting {

    /** The levels of lists and maps up to which a metadatum compares and prints by recursion, as a
      * case class does. It is faster, and enough for nearly all metadata. Printing takes some 16
      * frames a level.
      */
    val recursiveLevels: Int = 16

    /** The levels of lists and maps in `metadatum`, itself included */
    def levels(metadatum: Metadatum): Int = metadatum match
        case map: Metadatum.Map   => map.levels
        case list: Metadatum.List => list.levels
        case _                    => 0

    /** Whether two metadata are equal.
      *
      * It numbers the values in both, inner ones first, so that two have the same number if and
      * only if they are equal. A list is known by the numbers of its items, and a map by those of
      * its keys and values. So neither the order of the entries matters nor whether hashes collide,
      * and a key may be a map as deep as any.
      */
    def equal(one: Metadatum, other: Metadatum): Boolean = {
        val numbers = mutable.HashMap.empty[AnyRef, Int]
        number(one, numbers) == number(other, numbers)
    }

    /** A list or a map being numbered, with the numbers of what it holds so far: the items of a
      * list, and each key of a map with its value after it.
      */
    private final class Open(val metadatum: Metadatum, val held: Iterator[Metadatum]) {
        val numbers: ArrayBuffer[Int] = ArrayBuffer.empty

        /** What the metadatum is known by. The keys of a map are not equal, so neither are their
          * numbers.
          */
        def key: AnyRef = metadatum match
            case _: Metadatum.Map =>
                immutable.HashMap.from(numbers.grouped(2).map(entry => entry(0) -> entry(1)))
            case _ => numbers.toVector
    }

    private def number(metadatum: Metadatum, numbers: mutable.HashMap[AnyRef, Int]): Int = {
        def of(key: AnyRef): Int = numbers.getOrElseUpdate(key, numbers.size)
        def open(deep: Metadatum): Open = Open(
          deep,
          deep match
              case Metadatum.Map(entries) => entries.iterator.flatMap((k, v) => Iterator(k, v))
              case Metadatum.List(items)  => items.iterator
              case _                      => Iterator.empty
        )

        val opened = ArrayBuffer(open(metadatum))
        var result = -1
        while opened.nonEmpty do
            val innermost = opened.last
            if innermost.held.hasNext then
                val next = innermost.held.next()
                // one that compares by recursion is known by itself
                if levels(next) <= recursiveLevels then innermost.numbers += of(next)
                else opened += open(next)
            else
                opened.dropRightInPlace(1)
                val number = of(innermost.key)
                if opened.isEmpty then result = number else opened.last.numbers += number
        result
    }

    /** Prints a metadatum as a case class does, with a list as a `Vector`, and a map as a `Map`, in
      * the levels above the innermost [[recursiveLevels]].
      */
    def print(metadatum: Metadatum): String = {
        type Part = String | Metadatum
        def separated(parts: Iterator[Iterator[Part]]): Iterator[Part] =
            parts.zipWithIndex.flatMap((part, i) => if i == 0 then part else Iterator(", ") ++ part)
        def partsOf(deep: Metadatum): Iterator[Part] = deep match
            case Metadatum.Map(entries) =>
                val parts = entries.iterator.map((k, v) => Iterator[Part](k, " -> ", v))
                Iterator("Map(Map(") ++ separated(parts) ++ Iterator("))")
            case Metadatum.List(items) =>
                val parts = items.iterator.map(Iterator[Part](_))
                Iterator("List(Vector(") ++ separated(parts) ++ Iterator("))")
            case other => Iterator(other.toString)

        val text = new StringBuilder
        val opened = ArrayBuffer(partsOf(metadatum))
        while opened.nonEmpty do
            if opened.last.hasNext then
                opened.last.next() match
                    case part: String => text ++= part
                    case held: Metadatum =>
                        if levels(held) <= recursiveLevels then text ++= held.toString
                        else opened += partsOf(held)
            else opened.dropRightInPlace(1)
        text.result()
    }
}
