package scalus.cardano.node

import scalus.cardano.ledger.*
import scalus.testing.kit.Party.Alice

/** A transaction can state any `Word64` as a slot, in its validity interval and in its native
  * scripts (`SlotNo`, eras/allegra/impl/src/Cardano/Ledger/Allegra/Scripts.hs), and any 64 bit
  * number as the count of an "at least" script (`TimelockMOf`, there).
  */
class WideSlotTest extends BalancedTransactionTest {

    private val signed = Timelock.Signature(AddrKeyHash.fromByteString(Alice.addrKeyHash))

    /** Mints a token of `script` until `ttl`. */
    private def mint(script: Timelock, ttl: Option[Word64]): Seq[String] = {
        val native = Script.Native(script)
        val token = MultiAsset.asset(native.scriptHash, AssetName.empty, 1)
        failures(isValid = true, Coin.zero, Seq(native)) { body =>
            val out = body.outputs.head.value
            val minted = Output(out.address, out.value + Value(Coin.zero, token))
            body.copy(
              ttl = ttl,
              mint = Some(Mint(token)),
              outputs = body.outputs.updated(0, Sized(minted))
            )
        }
    }

    test("a native script that asks for at least a negative number of scripts mints") {
        assert(mint(Timelock.MOf(Long.MinValue, IndexedSeq.empty), None) == Nil)
    }

    test("a native script that can hold without an at least of 2^63 - 1 mints") {
        val never = Timelock.MOf(Long.MaxValue, IndexedSeq(signed))
        assert(mint(Timelock.AnyOf(IndexedSeq(never, signed)), None) == Nil)
        assert(mint(never, None).contains("ScriptWitnessNotValidatingUTXOW"))
    }

    for slot <- Seq(Word64(1L << 63), Word64.MaxValue) do
        test(s"a transaction valid until slot $slot is accepted") {
            assert(failures(isValid = true, 0L)(_.copy(ttl = Some(slot))) == Nil)
        }

        test(s"a transaction valid from slot $slot is refused by the rule of the interval") {
            assert(
              failures(isValid = true, 0L)(_.copy(validityStartSlot = Some(slot)))
                  .contains("OutsideValidityIntervalUTxO")
            )
        }

        test(s"a native script with the slot $slot mints when it holds") {
            assert(mint(Timelock.TimeExpire(slot), Some(slot)) == Nil)
            assert(
              mint(Timelock.AnyOf(IndexedSeq(signed, Timelock.TimeStart(slot))), None) == Nil
            )
        }

        test(s"a native script that holds only from slot $slot does not mint") {
            assert(
              mint(Timelock.TimeStart(slot), Some(slot))
                  .contains("ScriptWitnessNotValidatingUTXOW")
            )
        }
}
