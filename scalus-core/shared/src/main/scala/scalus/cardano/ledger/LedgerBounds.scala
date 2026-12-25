package scalus.cardano.ledger

import io.bullet.borer.Reader

/** Shared bounds checks for ledger types.
  */
private[ledger] object LedgerBounds {

    /** The ledger bounds `url` and `dns_name` by UTF-8 BYTE length, not character count:
      * `textSizeN` uses `lengthWord8` and is documented as "text with byte-length bounds"
      * (`libs/cardano-ledger-core/src/Cardano/Ledger/BaseTypes.hs:643-657`), and the CDDL says
      * `text .size (0 .. 128)` (`conway.cddl:489`, `:496`). `String.length` counts UTF-16 units,
      * which is never larger, so it must not be used for this.
      *
      * The bound is 128 from decoder version 9; earlier versions used 64, which is moot since we
      * support protocol version 10 and above.
      */
    def requireTextBytes(what: String, text: String, maxBytes: Int): Unit = {
        val size = text.getBytes(java.nio.charset.StandardCharsets.UTF_8).length
        require(size <= maxBytes, s"$what must be at most $maxBytes UTF-8 bytes, got $size")
    }

    /** Reads a slot, which the ledger reads as a `Word64`: it fails below 0. It also fails from
      * 2^63, which the ledger accepts below 2^64, because the slot is a `Long`.
      */
    def readSlot(r: Reader, what: String): SlotNo = {
        val slot = r.readLong()
        if slot < 0 then r.validationFailure(s"$what must not be negative, got $slot")
        slot
    }

    /** Reads a number that the ledger reads as a `Word16`: it fails below 0 and above 65535. */
    def readWord16(r: Reader, what: String): Int = {
        val value = r.readInt()
        if value < 0 || value > 0xffff then
            r.validationFailure(s"$what must be between 0 and 65535, got $value")
        value
    }

    /** Reads a number that the ledger reads as a `Word32`: it fails below 0. It also fails from
      * 2^31, which the ledger accepts below 2^32, because the value is an `Int`.
      */
    def readWord32(r: Reader, what: String): Int = {
        val value = r.readInt()
        if value < 0 then r.validationFailure(s"$what must be between 0 and 2^32 - 1, got $value")
        value
    }
}
