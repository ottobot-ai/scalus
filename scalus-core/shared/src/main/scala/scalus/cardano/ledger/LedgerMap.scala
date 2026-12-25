package scalus.cardano.ledger

import io.bullet.borer.{Decoder, Reader}

/** Reads a CBOR map as the ledger's `decodeMap` and `decodeMapByKey` read it
  * (cardano-ledger-binary, Decoding/Decoder.hs): from protocol version 9 a repeated key fails
  * decoding; before it, the last value for a key wins, as Haskell's `Map.fromList` keeps it.
  * borer's own `Map` decoder always keeps the last value.
  */
private[ledger] object LedgerMap {

    /** Reads a map and fails at the first repeated key. For types that exist only from protocol
      * version 9, such as governance actions and votes.
      */
    def readDistinct[K: Decoder, V: Decoder](r: Reader): Map[K, V] = {
        var map = Map.empty[K, V]
        readEntries(r) {
            val key = r.read[K]()
            if map.contains(key) then r.validationFailure(s"Repeated map key $key")
            map = map.updated(key, r.read[V]())
        }
        map
    }

    /** Reads the entries of a map of a definite or an indefinite length, each with `readEntry`.
      *
      * @param afterPeek
      *   whether the ledger takes the item for a map by its `peekTokenType`, matching `TypeMapLen`
      *   and `TypeMapLenIndef` but not `TypeMapLen64`: then a length written in 8 bytes fails. This
      *   needs a reader that parses the bytes as it goes, as every Scalus entry point does: one
      *   that replays items, from a borer stash or from a DOM, does not move its cursor.
      */
    def readEntries(r: Reader, afterPeek: Boolean = false)(readEntry: => Unit): Unit = {
        if r.hasMapHeader then
            val head = r.cursor
            val size = r.readMapHeader()
            if afterPeek then
                r.dataItem() // moves the cursor to the end of the head
                if r.cursor - head > 5 then
                    r.validationFailure("Expected a map whose length is not in 8 bytes")
            var i = 0L
            while i < size do
                readEntry
                i += 1
        else if r.hasMapStart then
            r.readMapStart()
            while !r.tryReadBreak() do readEntry
        else r.unexpectedDataItem(expected = "Map")
    }

    /** [[readDistinct]] from protocol version 9; before it, a repeated key keeps its last value. */
    def read[K: Decoder, V: Decoder](r: Reader)(using pv: ProtocolVersion): Map[K, V] =
        if pv >= ProtocolVersion.conwayPV then readDistinct[K, V](r) else r.read[Map[K, V]]()

    /** Reads a record encoded as a map from integer keys to fields, as the ledger's keyed decoders
      * (`SparseKeyed` and `decodeSparseKeyed` in cardano-ledger-binary) read it, at every protocol
      * version: the map may have a definite or an indefinite length, and a repeated key or a key
      * that `readField` does not know fails decoding.
      *
      * @param readField
      *   reads the field of a key and returns true, or returns false, reading nothing, for a key it
      *   does not know
      * @param afterPeek
      *   see [[readEntries]]
      */
    def readFields(r: Reader, typeName: String, afterPeek: Boolean = false)(
        readField: Int => Boolean
    ): Unit = {
        var seen = Set.empty[Int]
        readEntries(r, afterPeek) {
            val key = r.readInt()
            if seen.contains(key) then r.validationFailure(s"Repeated key $key in $typeName")
            seen += key
            if !readField(key) then r.validationFailure(s"Unknown key $key in $typeName")
        }
    }
}
