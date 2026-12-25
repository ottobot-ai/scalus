package scalus.cardano.ledger
package rules

// It's Allegra.validateOutsideValidityIntervalUTxO in cardano-ledger
object OutsideValidityIntervalValidator extends STS.Validator {
    override final type Error = TransactionException.OutsideValidityIntervalException

    override def validate(context: Context, state: State, event: Event): Result = {
        val transactionId = event.id
        val validityInterval = event.validityInterval
        val slot = context.env.slot

        if !validityInterval.contains(slot) then
            failure(
              TransactionException.OutsideValidityIntervalException(
                transactionId,
                validityInterval,
                slot
              )
            )
        else success
    }
}
