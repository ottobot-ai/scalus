package scalus.cardano.ledger

import io.bullet.borer.*
import scalus.serialization.cbor.NestedCbor
import scalus.uplc.builtin.ByteString

import java.nio.charset.StandardCharsets
import scala.collection.immutable
import scala.runtime.ScalaRunTime

/** Metadata is a map from metadatum labels to metadatum values */
type Metadata = Map[Word64, Metadatum]

/** Represents transaction metadata in Cardano.
  *
  * Metadata may nest as deep as the size of a transaction allows, some 16,000 levels. No method
  * here recurses over more than [[MetadatumNesting.recursiveLevels]] of them: a list and a map hold
  * their hash, and compare and print deeper values with [[MetadatumNesting]]. Code that walks
  * metadata must not recurse over the nesting either.
  */
sealed trait Metadatum
object Metadatum:
    /** Map metadata */
    final case class Map(entries: immutable.Map[Metadatum, Metadatum]) extends Metadatum:
        /** The levels of lists and maps, this one included */
        private[ledger] val levels: scala.Int = 1 + entries.foldLeft(0) { case (most, (k, v)) =>
            most.max(MetadatumNesting.levels(k)).max(MetadatumNesting.levels(v))
        }

        override val hashCode: scala.Int = ScalaRunTime._hashCode(this)

        override def equals(other: Any): Boolean = other match
            case that: Map =>
                (this eq that) || (hashCode == that.hashCode && levels == that.levels && {
                    if levels <= MetadatumNesting.recursiveLevels then entries == that.entries
                    else MetadatumNesting.equal(this, that)
                })
            case _ => false

        override def toString: String =
            if levels <= MetadatumNesting.recursiveLevels then ScalaRunTime._toString(this)
            else MetadatumNesting.print(this)

    /** List metadata */
    final case class List(items: IndexedSeq[Metadatum]) extends Metadatum:
        /** The levels of lists and maps, this one included */
        private[ledger] val levels: scala.Int =
            1 + items.foldLeft(0)((most, item) => most.max(MetadatumNesting.levels(item)))

        override val hashCode: scala.Int = ScalaRunTime._hashCode(this)

        override def equals(other: Any): Boolean = other match
            case that: List =>
                (this eq that) || (hashCode == that.hashCode && levels == that.levels && {
                    if levels <= MetadatumNesting.recursiveLevels then items == that.items
                    else MetadatumNesting.equal(this, that)
                })
            case _ => false

        override def toString: String =
            if levels <= MetadatumNesting.recursiveLevels then ScalaRunTime._toString(this)
            else MetadatumNesting.print(this)

    /** Integer metadata, see [[LargeInt]] for an integer that is not a `Long` */
    final case class Int(value: Long) extends Metadatum

    /** Integer metadata outside the range of a `Long`: from -2^64 to -2^63 - 1, or from 2^63 to
      * 2^64 - 1. The ledger takes the integers that are not big numbers in CBOR.
      *
      * A smaller one is an [[Int]], so that each integer has one representation. [[integer]] makes
      * the one for a number.
      */
    final case class LargeInt(value: BigInt) extends Metadatum:
        require(!value.isValidLong, s"$value is in the range of Metadatum.Int")
        require(
          value >= LargeInt.min && value <= LargeInt.max,
          s"An integer in metadata must be between -2^64 and 2^64 - 1, got $value"
        )

    object LargeInt:
        private val min: BigInt = -(BigInt(1) << 64)
        private val max: BigInt = (BigInt(1) << 64) - 1

    /** The integer `value`, which must be between -2^64 and 2^64 - 1 */
    def integer(value: BigInt): Metadatum =
        if value.isValidLong then Int(value.toLong) else LargeInt(value)

    /** Bytes metadata */
    final case class Bytes(value: ByteString) extends Metadatum

    /** Text metadata */
    final case class Text(value: String) extends Metadatum

    /** CBOR encoder for TransactionMetadatum.
      *
      * It does not recurse over the nesting: it keeps the lists and maps it has opened on the heap
      * (`NestedCbor.writeNested`), so how deep it writes does not depend on the stack of the thread
      * that writes. A list is written as borer writes an `IndexedSeq`, and a map entry by entry, in
      * its order.
      */
    given Encoder[Metadatum] with
        def write(w: Writer, value: Metadatum): Writer =
            NestedCbor.writeNested(w, value)(head(w, _))

        /** Writes `metadatum` without what it holds, and returns what it holds, or null. */
        private def head(w: Writer, metadatum: Metadatum): NestedCbor.Held[Metadatum] | Null = {
            metadatum match
                case Metadatum.Map(entries) =>
                    w.writeMapHeader(entries.size)
                    NestedCbor.Held(entries.iterator.flatMap((k, v) => Iterator(k, v)), false)

                case Metadatum.List(items) =>
                    w.writeArrayOpen(items.size)
                    NestedCbor.Held(items.iterator, true)

                case Metadatum.Int(value) =>
                    w.writeLong(value)
                    null

                case Metadatum.LargeInt(value) =>
                    // a negative integer n is written as the unsigned -1 - n
                    val negative = value < 0
                    w.writeOverLong(negative, (if negative then -1 - value else value).toLong)
                    null

                case Metadatum.Bytes(value) =>
                    w.writeBytes(value.bytes)
                    null

                case Metadatum.Text(value) =>
                    w.writeString(value)
                    null
        }

    /** CBOR decoder for TransactionMetadatum.
      *
      * It does not recurse over the nesting: it keeps the arrays and maps it has opened on the heap
      * (`NestedCbor`), so how deep it reads does not depend on the stack of the thread that reads.
      * As in the ledger, only the size of the input bounds the nesting.
      *
      * An array is read as borer reads an `IndexedSeq`, into a `Vector`, and a map as borer reads
      * an `immutable.Map`: a later entry of a key replaces an earlier one.
      */
    given Decoder[Metadatum] with

        /** A list being read: the items read so far, and how many are still to read, or -1 for an
          * indefinite array.
          */
        private final class OpenList(private var remaining: scala.Int)
            extends NestedCbor.Open[Metadatum] {
            private val items = IndexedSeq.newBuilder[Metadatum]

            def isComplete(r: Reader): Boolean = NestedCbor.isEnd(r, remaining)

            def add(item: Metadatum): Unit = {
                items += item
                if remaining > 0 then remaining -= 1
            }

            def close(r: Reader): Metadatum = Metadatum.List(items.result())
        }

        /** A map being read: the entries read so far, the key of the entry being read, and how many
          * entries are still to read, or -1 for an indefinite map.
          */
        private final class OpenMap(private var remaining: scala.Int)
            extends NestedCbor.Open[Metadatum] {
            private val entries = immutable.Map.newBuilder[Metadatum, Metadatum]
            private var key: Metadatum = null

            // a break between a key and its value is not the end of the map
            def isComplete(r: Reader): Boolean = (key eq null) && NestedCbor.isEnd(r, remaining)

            def add(item: Metadatum): Unit = {
                if key eq null then key = item
                else
                    entries += key -> item
                    key = null
                    if remaining > 0 then remaining -= 1
            }

            def close(r: Reader): Metadatum = Metadatum.Map(entries.result())
        }

        /** Reads as below protocol version 12 */
        def read(r: Reader): Metadatum = readAt(r)(using ProtocolVersion.conwayPV)

        /** Reads as the ledger at the protocol version: from version 3 bytes and text are of at
          * most 64 bytes, in chunks too.
          */
        private[ledger] def readAt(r: Reader)(using ProtocolVersion): Metadatum = {
            readItem(r) match
                case metadatum: Metadatum => metadatum
                case open: NestedCbor.Open[Metadatum @unchecked] =>
                    NestedCbor.readNested(open, r)(readItem(r))
        }

        private def checkSize(r: Reader, what: String, size: scala.Int)(using
            pv: ProtocolVersion
        ): Unit =
            if pv.toMajor > MajorProtocolVersion.shelleyPV && size > 64 then
                r.validationFailure(s"$what in metadata must be at most 64 bytes, got $size")

        /** Reads a metadatum that holds no other, or opens an array or a map. */
        private def readItem(
            r: Reader
        )(using ProtocolVersion): Metadatum | NestedCbor.Open[Metadatum] = {
            import io.bullet.borer.DataItem as DI
            r.dataItem() match {
                case DI.MapHeader | DI.MapStart =>
                    if r.hasMapHeader then OpenMap(NestedCbor.definite(r, r.readMapHeader(), "Map"))
                    else
                        r.readMapStart()
                        OpenMap(-1)

                case DI.ArrayHeader | DI.ArrayStart =>
                    if r.hasArrayHeader then
                        OpenList(NestedCbor.definite(r, r.readArrayHeader(), "Iterable"))
                    else
                        r.readArrayStart()
                        OpenList(-1)

                case DI.Int | DI.Long =>
                    Metadatum.Int(r.readLong())

                case DI.OverLong =>
                    val negative = r.overLongNegative
                    val unsigned = BigInt(java.lang.Long.toUnsignedString(r.readOverLong()))
                    Metadatum.LargeInt(if negative then -1 - unsigned else unsigned)

                case DI.Bytes | DI.BytesStart =>
                    val bytes = r.read[ByteString]()
                    checkSize(r, "Bytes", bytes.size)
                    Metadatum.Bytes(bytes)

                case DI.Text | DI.TextStart =>
                    val text = LedgerStrings.readText(r)
                    checkSize(r, "Text", text.getBytes(StandardCharsets.UTF_8).length)
                    Metadatum.Text(text)

                case other =>
                    r.validationFailure(s"Unexpected data item for TransactionMetadatum: $other")
            }
        }

/** Represents auxiliary data in a Cardano transaction */
enum AuxiliaryData:
    /** Shelley-era metadata */
    case Metadata(metadata: Map[Word64, Metadatum])

    /** Shelley-MA era combined metadata and scripts */
    case MetadataWithScripts(
        metadata: Map[Word64, Metadatum],
        nativeScripts: IndexedSeq[Timelock]
    )

    /** Alonzo-era and later metadata format with optional components. The V4 scripts come from
      * protocol version 12.
      */
    case AlonzoFormat(
        metadata: Option[Map[Word64, Metadatum]] = None,
        nativeScripts: IndexedSeq[Timelock] = IndexedSeq.empty,
        plutusV1Scripts: IndexedSeq[ByteString] = IndexedSeq.empty,
        plutusV2Scripts: IndexedSeq[ByteString] = IndexedSeq.empty,
        plutusV3Scripts: IndexedSeq[ByteString] = IndexedSeq.empty,
        plutusV4Scripts: IndexedSeq[ByteString] = IndexedSeq.empty
    )

    def getMetadata: Map[Word64, Metadatum] = this match
        case data: AuxiliaryData.Metadata            => data.metadata
        case data: AuxiliaryData.MetadataWithScripts => data.metadata
        case data: AuxiliaryData.AlonzoFormat        => data.metadata.getOrElse(Map.empty)

    def getNativeScripts: IndexedSeq[Timelock] = this match
        case _: AuxiliaryData.Metadata               => IndexedSeq.empty
        case data: AuxiliaryData.MetadataWithScripts => data.nativeScripts
        case data: AuxiliaryData.AlonzoFormat        => data.nativeScripts

    def getPlutusV1Scripts: IndexedSeq[ByteString] = this match
        case _: AuxiliaryData.Metadata            => IndexedSeq.empty
        case _: AuxiliaryData.MetadataWithScripts => IndexedSeq.empty
        case data: AuxiliaryData.AlonzoFormat     => data.plutusV1Scripts

    def getPlutusV2Scripts: IndexedSeq[ByteString] = this match
        case _: AuxiliaryData.Metadata            => IndexedSeq.empty
        case _: AuxiliaryData.MetadataWithScripts => IndexedSeq.empty
        case data: AuxiliaryData.AlonzoFormat     => data.plutusV2Scripts

    def getPlutusV3Scripts: IndexedSeq[ByteString] = this match
        case _: AuxiliaryData.Metadata            => IndexedSeq.empty
        case _: AuxiliaryData.MetadataWithScripts => IndexedSeq.empty
        case data: AuxiliaryData.AlonzoFormat     => data.plutusV3Scripts

    def getPlutusV4Scripts: IndexedSeq[ByteString] = this match
        case _: AuxiliaryData.Metadata            => IndexedSeq.empty
        case _: AuxiliaryData.MetadataWithScripts => IndexedSeq.empty
        case data: AuxiliaryData.AlonzoFormat     => data.plutusV4Scripts

    def getPlutusScripts: IndexedSeq[ByteString] =
        (getPlutusV1Scripts.view ++ getPlutusV2Scripts.view ++ getPlutusV3Scripts.view ++
            getPlutusV4Scripts.view).toIndexedSeq

    def getAllScripts: IndexedSeq[Timelock | ByteString] =
        (getNativeScripts.view ++ getPlutusScripts.view).toIndexedSeq

object AuxiliaryData:
    /** CBOR encoder for AuxiliaryData */
    given Encoder[AuxiliaryData] with
        def write(w: Writer, value: AuxiliaryData): Writer = value match
            case AuxiliaryData.Metadata(metadata) =>
                // Metadata is encoded directly
                w.write(metadata)

            case AuxiliaryData.MetadataWithScripts(metadata, nativeScripts) =>
                // Array of [metadata, scripts]
                w.writeArrayHeader(2)
                w.write(metadata)

                // Write scripts array
                w.writeArrayHeader(nativeScripts.size)
                nativeScripts.foreach(nativeScript => w.write(nativeScript))
                w

            case AuxiliaryData.AlonzoFormat(
                  metadata,
                  nativeScripts,
                  plutusV1Scripts,
                  plutusV2Scripts,
                  plutusV3Scripts,
                  plutusV4Scripts
                ) =>
                // Calculate map size
                var mapSize = 0
                if metadata.isDefined then mapSize += 1
                if nativeScripts.nonEmpty then mapSize += 1
                if plutusV1Scripts.nonEmpty then mapSize += 1
                if plutusV2Scripts.nonEmpty then mapSize += 1
                if plutusV3Scripts.nonEmpty then mapSize += 1
                if plutusV4Scripts.nonEmpty then mapSize += 1

                // Write the tag 259 first
                w.writeTag(Tag.Other(259))

                // Then write the map with all fields
                w.writeMapHeader(mapSize)

                // Metadata (key 0)
                metadata.foreach { md =>
                    w.writeInt(0)
                    w.write(md)
                }

                // Native scripts (key 1)
                if nativeScripts.nonEmpty then
                    w.writeInt(1)
                    w.writeIndexedSeq(nativeScripts)

                // Plutus V1 scripts (key 2)
                if plutusV1Scripts.nonEmpty then
                    w.writeInt(2)
                    w.writeIndexedSeq(plutusV1Scripts)

                // Plutus V2 scripts (key 3)
                if plutusV2Scripts.nonEmpty then
                    w.writeInt(3)
                    w.writeIndexedSeq(plutusV2Scripts)

                // Plutus V3 scripts (key 4)
                if plutusV3Scripts.nonEmpty then
                    w.writeInt(4)
                    w.writeIndexedSeq(plutusV3Scripts)

                // Plutus V4 scripts (key 5)
                if plutusV4Scripts.nonEmpty then
                    w.writeInt(5)
                    w.writeIndexedSeq(plutusV4Scripts)

                w

    /** CBOR decoder for AuxiliaryData, as the ledger decodes it at the protocol version
      * (`AlonzoTxAuxDataRaw` in Alonzo/TxAuxData.hs). The map of the Alonzo format may have a
      * definite or an indefinite length; a repeated key and an unknown key fail, and so does the
      * key of a Plutus version that the protocol version does not have: key 5, the V4 scripts,
      * comes with protocol version 12.
      */
    given decoder(using pv: ProtocolVersion): Decoder[AuxiliaryData] =
        Decoder { r =>
            import io.bullet.borer.DataItem as DI

            /** Reads the scripts of `language`, which the protocol version must have */
            def plutusScripts(language: Language): IndexedSeq[ByteString] = {
                if pv.toMajor < language.introducedInVersion then
                    r.validationFailure(
                      s"$language is not supported until protocol version " +
                          s"${language.introducedInVersion.version}"
                    )
                given Decoder[ByteString] = Decoder(LedgerStrings.readBytes(_))
                r.read[IndexedSeq[ByteString]]()
            }

            /** Reads the metadata labels as the ledger's `decodeMap`: from protocol version 9 a
              * repeated label fails
              */
            def readMetadata(): scalus.cardano.ledger.Metadata =
                given Decoder[Metadatum] = Decoder(Metadatum.given_Decoder_Metadatum.readAt(_))
                LedgerMap.read[Word64, Metadatum](r)

            r.dataItem() match
                case DI.Tag if r.tryReadTag(Tag.Other(259)) =>
                    // Alonzo format with tag
                    // We've already consumed the tag, now read the map
                    var metadata: Option[Map[Word64, Metadatum]] =
                        None
                    var nativeScripts = IndexedSeq.empty[Timelock]
                    var plutusV1Scripts = IndexedSeq.empty[ByteString]
                    var plutusV2Scripts = IndexedSeq.empty[ByteString]
                    var plutusV3Scripts = IndexedSeq.empty[ByteString]
                    var plutusV4Scripts = IndexedSeq.empty[ByteString]

                    LedgerMap.readFields(r, "AuxiliaryData") {
                        case 0 =>
                            metadata = Some(readMetadata())
                            true
                        case 1 =>
                            nativeScripts = r.read[IndexedSeq[Timelock]]()
                            true
                        case 2 =>
                            plutusV1Scripts = plutusScripts(Language.PlutusV1)
                            true
                        case 3 =>
                            plutusV2Scripts = plutusScripts(Language.PlutusV2)
                            true
                        case 4 =>
                            plutusV3Scripts = plutusScripts(Language.PlutusV3)
                            true
                        case 5 =>
                            plutusV4Scripts = plutusScripts(Language.PlutusV4)
                            true
                        case _ => false
                    }

                    AuxiliaryData.AlonzoFormat(
                      metadata,
                      nativeScripts,
                      plutusV1Scripts,
                      plutusV2Scripts,
                      plutusV3Scripts,
                      plutusV4Scripts
                    )

                case DI.MapHeader | DI.MapStart =>
                    // Simple metadata format
                    AuxiliaryData.Metadata(readMetadata())

                case DI.ArrayHeader | DI.ArrayStart =>
                    // MetadataWithScripts format, a record of 2, which may be of an indefinite
                    // length from protocol version 12
                    def readFields(r: Reader) = {
                        val metadata = readMetadata()
                        AuxiliaryData.MetadataWithScripts(metadata, r.read[IndexedSeq[Timelock]]())
                    }
                    if pv < ProtocolVersion.dijkstraPV then
                        // Shelley has no array form, so none of its transactions has the odd one
                        if pv < ProtocolVersion.allegraPV then LedgerRecord.requireDefinite(r)
                        LedgerRecord.readBefore12(r, 2, "MetadataWithScripts")(readFields)
                    else
                        val indefinite = r.tryReadArrayStart()
                        if !indefinite then
                            val size = r.readArrayHeader()
                            if size != 2 then
                                r.validationFailure(
                                  s"Expected 2 elements for MetadataWithScripts, got $size"
                                )
                        val result = readFields(r)
                        if indefinite && !r.tryReadBreak() then
                            r.validationFailure("Expected 2 elements for MetadataWithScripts")
                        result

                case di =>
                    r.validationFailure(
                      s"Expected Map, MapStart, Array, or ArrayStart for AuxiliaryData, got ${DataItem
                              .stringify(di)}"
                    )
        }

    /** The given decoder of Scalus 1.5, kept under its name for compiled code. It reads at protocol
      * version 9, so it fails on V4 scripts.
      */
    @deprecated("use AuxiliaryData.decoder, which takes the protocol version", "1.5.0")
    object given_Decoder_AuxiliaryData extends Decoder[AuxiliaryData]:
        def read(r: Reader): AuxiliaryData = decoder(using ProtocolVersion.conwayPV).read(r)
