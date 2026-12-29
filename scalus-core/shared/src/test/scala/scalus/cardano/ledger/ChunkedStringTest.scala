package scalus.cardano.ledger

import scala.util.matching.Regex

/** Byte strings in chunks, of an indefinite length, in each place of a transaction that holds one.
  *
  * The ledger's `decodeBytes` (cardano-ledger-binary, Decoding/Decoder.hs) takes a byte string in
  * chunks from protocol version 12 only, and never a chunk in chunks.
  */
class ChunkedStringTest extends RawTransactionTest {

    private val script = "«4e4d01000033222220051200120011»"
    private val address = s"«61$keyHash»"
    private val credential = s"8200«$keyHash»"
    private val anchor = s"82626162«$hash32»"
    private val account1 = s"«e0$keyHash»"
    private val actionId = s"82«$hash32»00"
    private val native = s"8200«$keyHash»"
    private val asset = s"a1«$keyHash»a1«616263»01"

    /** Fields of a body, in which each byte string between « and » is one to put in chunks */
    private val fields: Seq[(Int, String)] = Seq(
      0 -> s"81825820${hash32}00",
      1 -> s"8182${address}00",
      1 -> s"8183${address}00«$hash32»",
      1 -> s"8182${address}8201$asset",
      1 -> s"81a200${address}018201$asset",
      1 -> s"81a300${address}0100028200«$hash32»",
      1 -> s"81a300${address}0100028201d818«01»",
      1 -> s"81a300${address}010003d818«82008200581c$keyHash»",
      1 -> s"81a300${address}010003d818«8202454401020304»",
      4 -> s"d90102818200$credential",
      4 -> s"d90102818302$credential«$keyHash»",
      4 -> (s"d90102818a03«$keyHash»«$hash32»0000d81e820102$account1" +
          s"81«$keyHash»818400f6«01020304»«${"00" * 16}»82626162«$hash32»"),
      4 -> s"d90102818304«$keyHash»01",
      4 -> s"d90102818309${credential}8200«$keyHash»",
      4 -> s"d90102818309${credential}8201«$keyHash»",
      4 -> s"d9010281830e8201«$keyHash»$credential",
      4 -> s"d90102818410${credential}00$anchor",
      5 -> s"a1${account1}00",
      7 -> s"«$hash32»",
      9 -> asset,
      11 -> s"«$hash32»",
      13 -> s"8182«$hash32»00",
      14 -> s"81«$keyHash»",
      16 -> s"82${address}00",
      18 -> s"8182«$hash32»00",
      19 -> s"a18202«$keyHash»a1${actionId}8201$anchor",
      19 -> s"a18204«$keyHash»a1${actionId}8201f6",
      20 -> s"818400${account1}8400${actionId}a10000«$keyHash»$anchor",
      20 -> s"818400${account1}8301${actionId}820a00$anchor",
      20 -> s"818400${account1}8302a1${account1}00f6$anchor",
      20 -> s"818400${account1}8504f681${credential}a1${credential}01d81e820102$anchor",
      20 -> s"818400${account1}8305${actionId}82$anchor«$keyHash»$anchor"
    )

    private val witnesses = Seq(
      s"a1008182«$hash32»«${"00" * 64}»",
      s"a10181$native",
      s"a1028184«$hash32»«${"00" * 64}»«$hash32»«a0»",
      s"a10381$script",
      s"a10681$script",
      s"a10781$script"
    )

    private val auxiliaryData = Seq(
      s"82a081$native",
      s"d90103a10181$native",
      s"d90103a10281$script",
      s"d90103a10381$script",
      s"d90103a10481$script"
    )

    private val marked: Regex = "«([0-9a-f]*)»".r

    private def bytes(hex: String): String = {
        val size = hex.length / 2
        if size < 24 then f"${0x40 + size}%02x$hex" else f"58$size%02x$hex"
    }

    private def whole(template: String): String =
        marked.replaceAllIn(template, m => bytes(m.group(1)))

    /** The template with one of its byte strings written by `write`, for each */
    private def eachWritten(template: String)(write: String => String): Seq[String] =
        marked
            .findAllMatchIn(template)
            .map { m =>
                whole(template.take(m.start)) + write(m.group(1)) + whole(template.drop(m.end))
            }
            .toSeq

    private def twoChunks(hex: String): String = {
        val (first, second) = hex.splitAt(hex.length / 4 * 2)
        s"5f${bytes(first)}${bytes(second)}ff"
    }

    private def decodings(version: ProtocolVersion)(
        written: String => Seq[String]
    ): Seq[(String, scala.util.Try[Transaction])] = {
        // from version 12 the guards may hold credentials, and certificates without a deposit fail
        val body = for
            (key, template) <- fields
            if !(version >= ProtocolVersion.dijkstraPV && template.startsWith("d90102818200"))
            field <- written(template)
        yield s"$key: $field" -> decodeParts(Map(key -> field), "a0", true, "f6", version)
        val witness = witnesses
            .flatMap(written)
            .map(w => s"witnesses $w" -> decodeParts(Map.empty, w, true, "f6", version))
        val auxiliary = auxiliaryData
            .flatMap(written)
            .map(a => s"auxiliary $a" -> decodeParts(Map.empty, "a0", true, a, version))
        body ++ witness ++ auxiliary
    }

    test("byte strings of a definite length decode in every place") {
        for version <- conwayVersions; (place, decoded) <- decodings(version)(t => Seq(whole(t))) do
            assert(decoded.isSuccess, s"$place at $version: $decoded")
    }

    test("a byte string in chunks decodes from protocol version 12 only") {
        for
            version <- conwayVersions
            (place, decoded) <- decodings(version)(eachWritten(_)(twoChunks))
        do
            if version >= ProtocolVersion.dijkstraPV then
                assert(decoded.isSuccess, s"$place at $version: $decoded")
            else assertRefused(decoded, "A string of an indefinite length", s"$place at $version")
    }

    test("a byte string whose chunk is in chunks is refused at every version") {
        for
            version <- conwayVersions
            (place, decoded) <- decodings(version)(eachWritten(_)(hex => s"5f${twoChunks(hex)}ff"))
        do assert(decoded.isFailure, s"$place at $version: $decoded")
    }
}
