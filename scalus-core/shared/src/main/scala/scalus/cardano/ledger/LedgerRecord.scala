package scalus.cardano.ledger

import io.bullet.borer.{DataItem, Reader}

/** Reads a record that starts with an integer tag, as the ledger's `decodeRecordSum` reads it
  * (cardano-ledger-binary, Decoding/Decoder.hs): the array may have a definite or an indefinite
  * length, and must hold exactly the elements of the tag's record.
  */
private[ledger] object LedgerRecord {

    /** @param readElements
      *   gets the tag, reads the elements after it, and returns the size of the record, the tag
      *   included, with its value
      */
    def readSum[A](r: Reader, typeName: String)(readElements: Int => (Int, A)): A = {
        val length = if r.tryReadArrayStart() then -1L else r.readArrayHeader()
        val (size, value) = readElements(r.readInt())
        if length >= 0 && length != size then
            r.validationFailure(s"Expected $size elements for $typeName, got $length")
        r.readArrayClose(length < 0, value)
    }

    /** Reads a record of `size` fields as `RecD` of the ledger reads it below version 12
      * (cardano-ledger-binary, Decoding/Coders.hs): it reads the head of the array and, for an
      * array of an indefinite length, the break, and only then the fields. So the array has a
      * definite length, or it is written as empty (`9f ff`) with its fields after it.
      */
    def readBefore12[A](r: Reader, size: Int, typeName: String)(readFields: Reader => A): A =
        if r.tryReadArrayStart() then
            if !r.tryReadBreak() then
                r.validationFailure(
                  s"Expected Array of a definite length for $typeName, or one that ends before its fields"
                )
        else
            val length = r.readArrayHeader()
            if length != size then
                r.validationFailure(s"Expected $size elements for $typeName, got $length")
        readFields(r)

    /** Fails before an array of an indefinite length */
    def requireDefinite(r: Reader): Unit =
        if r.dataItem() == DataItem.ArrayStart then
            r.unexpectedDataItem(expected = "Array of a definite length")
}
