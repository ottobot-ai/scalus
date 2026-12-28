package scalus.cardano.ledger

import scalus.json.Json
import upickle.core.{ArrVisitor, ObjVisitor, Visitor}
import upickle.default.Reader

import java.math.{BigDecimal as JBigDecimal, BigInteger}
import scala.collection.mutable

/** Reads JSON with upickle and keeps every number exact.
  *
  * `ujson.Value` holds a number as a `Double`, which rounds an integer above 2^53. A reader that
  * goes through it cannot tell the integer of the text any more. This one takes the text of the
  * number.
  */
private[cardano] object ExactJson {

    /** The largest exponent that aeson takes for an integer (`withBoundedScientific`). A number
      * with a greater one has more digits than any amount, and to expand it can exhaust the memory.
      */
    private val maxExponent = 1024

    /** The integer that `number` is. Fails for a fraction, as the ledger's JSON does. */
    def integer(number: BigDecimal): BigInteger = {
        val exact = number.bigDecimal
        if exact.signum == 0 then BigInteger.ZERO
        else if exact.scale < -maxExponent then
            throw new IllegalArgumentException(s"the number $exact is too large")
        else
            try exact.toBigIntegerExact
            catch
                case _: ArithmeticException =>
                    throw new IllegalArgumentException(s"$exact is not an integer")
    }

    /** The integer in a JSON number, or in a string of its digits */
    def integer(json: Json): BigInteger = json match
        case Json.Str(digits) => new BigInteger(digits)
        case number           => integer(number.num)

    /** Reads the tree of [[Json]]. From a `ujson.Value`, which is rounded already, a number is what
      * its `Double` stands for.
      */
    val reader: Reader[Json] = new Reader[Json] {
        private def number(value: JBigDecimal): Json = Json.Num(BigDecimal.exact(value))

        def visitArray(length: Int, index: Int): ArrVisitor[Any, Json] =
            new ArrVisitor[Any, Json] {
                private val items = mutable.ArrayBuffer.empty[Json]
                def subVisitor: Visitor[?, ?] = reader
                def visitValue(item: Any, index: Int): Unit = items += item.asInstanceOf[Json]
                def visitEnd(index: Int): Json = Json.Arr(items)
            }

        def visitObject(
            length: Int,
            jsonableKeys: Boolean,
            index: Int
        ): ObjVisitor[Any, Json] =
            new ObjVisitor[Any, Json] {
                private val fields = mutable.LinkedHashMap.empty[String, Json]
                private var key = ""
                def visitKey(index: Int): Visitor[?, ?] = upickle.core.StringVisitor
                def visitKeyValue(name: Any): Unit = key = name.toString
                def subVisitor: Visitor[?, ?] = reader
                def visitValue(value: Any, index: Int): Unit =
                    fields(key) = value.asInstanceOf[Json]
                def visitEnd(index: Int): Json = Json.Obj(fields)
            }

        def visitNull(index: Int): Json = Json.Null
        def visitFalse(index: Int): Json = Json.Bool(false)
        def visitTrue(index: Int): Json = Json.Bool(true)
        def visitString(text: CharSequence, index: Int): Json = Json.Str(text.toString)
        def visitChar(char: Char, index: Int): Json = Json.Str(char.toString)

        def visitFloat64StringParts(
            text: CharSequence,
            decIndex: Int,
            expIndex: Int,
            index: Int
        ): Json = number(new JBigDecimal(text.toString))
        def visitFloat64String(text: String, index: Int): Json = number(new JBigDecimal(text))
        def visitFloat64(d: Double, index: Int): Json = number(new JBigDecimal(d))
        def visitFloat32(d: Float, index: Int): Json = number(new JBigDecimal(d.toDouble))
        def visitInt32(i: Int, index: Int): Json = number(JBigDecimal.valueOf(i.toLong))
        def visitInt64(i: Long, index: Int): Json = number(JBigDecimal.valueOf(i))
        def visitUInt64(i: Long, index: Int): Json =
            number(new JBigDecimal(new BigInteger(java.lang.Long.toUnsignedString(i))))

        def visitBinary(bytes: Array[Byte], offset: Int, len: Int, index: Int): Json =
            throw new upickle.core.Abort("expected JSON, got binary data")
        def visitExt(tag: Byte, bytes: Array[Byte], offset: Int, len: Int, index: Int): Json =
            throw new upickle.core.Abort("expected JSON, got a MessagePack extension")
    }
}
