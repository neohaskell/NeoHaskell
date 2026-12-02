-- | Create a deterministic retained text receipt from its recorded request.
module Receipt.Outbound where

import Core
import Integration (CreateFileRequest (..))
import Integration qualified
import Receipt.Core
import Receipt.RecordReceipt (RecordReceipt (..))
import Service.OutboundIntegration.TH (outboundIntegrationFullEvent)
import Task qualified
import Text qualified
import Uuid qualified

data ReceiptOutbound = ReceiptOutbound

type instance EntityOf ReceiptOutbound = ReceiptEntity

handleEvent :: ReceiptEntity -> ReceiptEvent -> Integration.Outbound
handleEvent _ event = case event of
  ReceiptRequested identifier owner content _ -> Integration.batch [
    Integration.action \context -> do
      files <- case context.fileAccess of
        Nothing -> Task.throw (Integration.ValidationError "File storage is not configured")
        Just access -> Task.yield access
      ref <- files.createFile CreateFileRequest {
        owner = owner,
        creationKey = Text.joinWith "-" ["receipt", "v1", Uuid.toText identifier],
        filename = "receipt.txt",
        contentType = "text/plain",
        content = Text.toBytes content
      } |> Task.mapError (\_ -> Integration.UnexpectedError "Receipt storage failed")
      Integration.emitCommand RecordReceipt { documentId = identifier, fileRef = ref }
    ]
  _ -> Integration.none

outboundIntegrationFullEvent ''ReceiptOutbound
