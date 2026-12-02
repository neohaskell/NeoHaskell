-- | Connect receipt requests, retained-file work and the internal completion decision.
module Receipt.Feature (receiptFlow) where

import Receipt.Core
import Receipt.RequestReceipt (RequestReceipt)
import Receipt.ReleaseReceiptCompletion (ReleaseReceiptCompletion)
import Receipt.RecordReceipt (RecordReceipt)
import Receipt.Outbound (ReceiptOutbound)
import Receipt.Query (ReceiptStatus)
import Service.EventModel

receiptFlow :: FeatureAction
receiptFlow = feature "Retained receipts" do
  chapter "Create and recover a receipt" do
    slice "Request receipt" do
      entity @ReceiptEntity do
        command @RequestReceipt do
          produces @ReceiptEvent
    slice "Release completion" do
      entity @ReceiptEntity do
        command @ReleaseReceiptCompletion do
          produces @ReceiptEvent
    slice "Record receipt" do
      entity @ReceiptEntity do
        command @RecordReceipt do
          produces @ReceiptEvent
    slice "Read receipt status" do
      query @ReceiptStatus do
        readsFrom @ReceiptEntity do
          onEvent @ReceiptEvent
    slice "Create retained receipt" do
      outboundIntegration @ReceiptOutbound do
        onEvent @ReceiptEvent
        triggersCommand @RecordReceipt do
          onTargetEntity @ReceiptEntity
