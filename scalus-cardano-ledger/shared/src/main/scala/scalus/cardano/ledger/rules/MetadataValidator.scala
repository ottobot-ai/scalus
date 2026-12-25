package scalus.cardano.ledger
package rules

import scalus.uplc.builtin.{platform, ByteString}

import java.nio.charset.StandardCharsets
import scala.collection.mutable.ArrayBuffer

// It's part of Shelley.validateMetadata in cardano-ledger
object MetadataValidator extends STS.Validator {
    override final type Error = TransactionException.MetadataException

    override def validate(context: Context, state: State, event: Event): Result = {
        val transactionId = event.id
        val body = event.body.value

        val auxiliaryDataOption = event.auxiliaryData
        val auxiliaryDataHashOption = body.auxiliaryDataHash
        val majorProtocolVersion = MajorProtocolVersion(context.env.params.protocolVersion.major)

        (auxiliaryDataHashOption, auxiliaryDataOption) match
            case (None, None) => success

            case (Some(auxiliaryDataHash), None) =>
                failure(
                  TransactionException.MetadataException.MissingAuxiliaryDataException(
                    transactionId,
                    auxiliaryDataHash
                  )
                )

            case (None, Some(KeepRawValue(auxiliaryData))) =>
                failure(
                  TransactionException.MetadataException.MissingAuxiliaryDataHashException(
                    transactionId,
                    auxiliaryData
                  )
                )

            case (
                  Some(expectedAuxiliaryDataHash),
                  Some(KeepRaw(auxiliaryData, cborAuxiliaryData))
                ) =>
                val actualAuxiliaryDataHash = AuxiliaryDataHash.fromByteString(
                  platform.blake2b_256(ByteString.unsafeFromArray(cborAuxiliaryData))
                )

                if actualAuxiliaryDataHash != expectedAuxiliaryDataHash then
                    return failure(
                      TransactionException.MetadataException.InvalidAuxiliaryDataHashException(
                        transactionId,
                        actualAuxiliaryDataHash,
                        expectedAuxiliaryDataHash
                      )
                    )

                if majorProtocolVersion <= MajorProtocolVersion.shelleyPV then return success

                if isValidAuxiliaryData(auxiliaryData, majorProtocolVersion) then success
                else
                    failure(
                      TransactionException.MetadataException.InvalidAuxiliaryDataException(
                        transactionId,
                        auxiliaryData
                      )
                    )
    }

    private def isValidAuxiliaryData(
        auxiliaryData: AuxiliaryData,
        majorProtocolVersion: MajorProtocolVersion
    ): Boolean = {
        isValidAuxiliaryMetadata(auxiliaryData) && isValidAuxiliaryPlutusScripts(
          auxiliaryData,
          majorProtocolVersion
        )
    }

    private def isValidAuxiliaryMetadata(auxiliaryData: AuxiliaryData): Boolean = {
        auxiliaryData.getMetadata.view.values.forall(isValidMetadatum)
    }

    /** It keeps what is left to check on the heap: metadata may nest deeper than a stack allows. */
    private def isValidMetadatum(metadatum: Metadatum): Boolean = {
        val held = ArrayBuffer(Iterator(metadatum))
        var valid = true
        while valid && held.nonEmpty do
            if held.last.hasNext then
                held.last.next() match
                    case Metadatum.Int(_)       => ()
                    case Metadatum.LargeInt(_)  => ()
                    case Metadatum.Bytes(bytes) => valid = bytes.length <= MaxSize
                    case Metadatum.Text(str) =>
                        valid = str.getBytes(StandardCharsets.UTF_8).length <= MaxSize
                    case Metadatum.List(items) => held += items.iterator
                    case Metadatum.Map(entries) =>
                        held += entries.iterator.flatMap((key, value) => Iterator(key, value))
            else held.dropRightInPlace(1)
        valid
    }

    private def isValidAuxiliaryPlutusScripts(
        auxiliaryData: AuxiliaryData,
        majorProtocolVersion: MajorProtocolVersion
    ): Boolean = {
        auxiliaryData.getPlutusV1Scripts.forall {
            PlutusScript.isWellFormed(_, Language.PlutusV1, majorProtocolVersion)
        } && auxiliaryData.getPlutusV2Scripts.forall {
            PlutusScript.isWellFormed(_, Language.PlutusV2, majorProtocolVersion)
        } && auxiliaryData.getPlutusV3Scripts.forall {
            PlutusScript.isWellFormed(_, Language.PlutusV3, majorProtocolVersion)
        } && auxiliaryData.getPlutusV4Scripts.forall {
            PlutusScript.isWellFormed(_, Language.PlutusV4, majorProtocolVersion)
        }
    }

    private val MaxSize = 64
}
