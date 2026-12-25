package scalus.serialization.cbor

import io.bullet.borer.{Borer, Cbor as Cborer, Decoder, Encoder, Input, Output, Receiver}
import scalus.uplc.builtin.ByteString

/** Utility object for CBOR (Concise Binary Object Representation) encoding and decoding operations.
  *
  * Provides convenient methods for serializing Scala objects to CBOR format and deserializing CBOR
  * data back to Scala objects using the borer library.
  */
object Cbor {

    /** Encodes a value to CBOR format.
      *
      * This implementation allows [[scalus.cardano.ledger.KeepRaw]] to store original CBOR bytes
      * when encoding. It writes without borer's validation, so the nesting depth is not limited to
      * borer's 1000 levels, which `Data.toCbor` and the `serialiseData` builtin rely on.
      * @note
      *   this method uses a workaround to enable storing original CBOR bytes described
      *   [here](https://github.com/sirthias/borer/issues/761#issuecomment-2939269119)
      *
      * @param value
      *   the value to encode
      * @tparam A
      *   the type of the value, must have an implicit Encoder available
      * @return
      *   the CBOR-encoded data as a byte array
      */
    def encode[A: Encoder](value: A): Array[Byte] = {
        val output = Output.ToByteArray(bufferSize = 1024, allowBufferCaching = true)
        val writer = Cborer.writer(output, Cborer.EncodingConfig(), Receiver.nopTransformer)
        writer.write(value)
        output.result()
    }

    def encodeToByteString[A: Encoder](value: A): ByteString = {
        ByteString.unsafeFromArray(encode(value))
    }

    /** Borer's decoding configuration without its limit of 1000 nesting levels.
      *
      * The reference `decodeData` has no limit on the nesting depth, and the ledger reads a datum
      * or a redeemer with it, so a transaction may nest as deep as its size allows. Borer's
      * validation grows its state per level only as it enters the levels, so the limit costs
      * nothing up front. A decoder must not recurse over a nesting the input chooses, or the stack
      * of the thread that reads would bound it: the decoders of `Data`, of metadata and of native
      * scripts keep the arrays and maps they have opened on the heap.
      */
    private[scalus] val decodingConfig: Cborer.DecodingConfig =
        Cborer.DecodingConfig(maxNestingLevels = Int.MaxValue)

    /** The nesting levels of arrays that the decoder of native scripts reads. Metadata had the
      * limit too, hence the name, and has none now.
      *
      * It is borer's default limit, which bounded every decoder before [[decodingConfig]] lifted
      * it, and native scripts keep it: a script nested deeper fails to decode. The ledger has no
      * such limit. The decoder and the encoder no longer recurse over the nesting ([[NestedCbor]]),
      * but what is done with a script afterwards still may: its equality, its hash, its `toString`
      * and its evaluation recurse over it as case classes do. The limit bounds them too.
      */
    private[scalus] val maxMetadataAndScriptNestingLevels: Int = 1000

    /** Decodes CBOR data back to a Scala object of the specified type, with [[decodingConfig]].
      *
      * @param data
      *   the CBOR-encoded byte array to decode
      * @tparam A
      *   the target type to decode to, must have an implicit Decoder available
      * @return
      *   the decoded object of type A
      * @throws io.bullet.borer.Borer.Error
      *   if the data cannot be decoded to the specified type: a
      *   [[io.bullet.borer.Borer.Error.General]] only where a decoder has a defect, see
      *   [[inputError]]
      */
    def decode[A: Decoder](data: Array[Byte]): A = {
        Cborer.decode(data).withConfig(decodingConfig).to[A].valueEither match
            case Right(value) => value
            case Left(error)  => throw inputError(error)
    }

    /** `error`, with an `IllegalArgumentException` in a decoder as borer's `ValidationFailure`.
      *
      * The types that a decoder makes check what they hold with `require`, such as the size of a
      * hash, and borer the number of a tag. What they refuse while decoding is invalid input, but
      * borer wraps their exception in a `General` error as it does any other, such as a
      * `NoSuchElementException`, which is a defect of the decoder. The exception is among the
      * suppressed ones of the error.
      */
    private def inputError(
        error: Borer.Error[Input.Position]
    ): Borer.Error[Input.Position] = error match
        case general: Borer.Error.General[Input.Position @unchecked] =>
            general.getCause match
                case refusal: IllegalArgumentException =>
                    val failure =
                        Borer.Error.ValidationFailure(
                          general.io,
                          String.valueOf(refusal.getMessage)
                        )
                    failure.addSuppressed(refusal)
                    failure
                case _ => general
        case _ => error

    /** Decodes the first CBOR item of `data` and ignores the bytes after it, with
      * [[decodingConfig]].
      *
      * @return
      *   the value, or the error that borer reports for input that is not a valid `A`. An exception
      *   that the decoder itself throws is a bug, not bad input, and is rethrown as it is, where
      *   borer would wrap it in a [[io.bullet.borer.Borer.Error.General]].
      */
    private[scalus] def decodePrefix[A: Decoder](
        data: Array[Byte]
    ): Either[Borer.Error[Input.Position], A] =
        Cborer.decode(data).withPrefixOnly.withConfig(decodingConfig).to[A].valueEither match
            case Left(e: Borer.Error.General[?]) => throw e.getCause.nn
            case result                          => result

    /** Unwraps the CBOR byte string that `data` starts with: returns its content, without the
      * header, and the bytes after that byte string.
      *
      * Reads the byte string as cborg's `decodeBytes` does, which is how the ledger reads a Plutus
      * script: the length must be definite, and may be encoded in more bytes than it needs.
      *
      * @throws IllegalArgumentException
      *   if `data` does not start with a definite-length byte string
      */
    private[scalus] def unwrapCborByteString(data: Array[Byte]): (Array[Byte], Array[Byte]) = {
        require(data.nonEmpty, "Expected a CBOR byte string, got end of input")
        // the length follows the header byte as a big-endian unsigned integer of `size` bytes
        def length(size: Int): Long = {
            require(data.length > size, "CBOR byte string header is cut short")
            (1 to size).foldLeft(0L)((n, i) => (n << 8) | (data(i) & 0xff))
        }
        val (headerSize, contentSize) = data(0) & 0xff match
            case h if h >= 0x40 && h <= 0x57 => (1, (h - 0x40).toLong)
            case 0x58                        => (2, length(1))
            case 0x59                        => (3, length(2))
            case 0x5a                        => (5, length(4))
            case 0x5b                        => (9, length(8))
            case h =>
                throw new IllegalArgumentException(
                  f"Expected a definite-length CBOR byte string, got header byte 0x$h%02x"
                )
        // a 64-bit length above Long.MaxValue reads as negative
        require(
          contentSize >= 0 && contentSize <= data.length - headerSize,
          s"CBOR byte string of $contentSize bytes, but only ${data.length - headerSize} bytes follow its header"
        )
        val end = headerSize + contentSize.toInt
        (data.slice(headerSize, end), data.drop(end))
    }
}
