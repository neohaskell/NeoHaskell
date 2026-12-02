-- | Register the signed-in inspection command and its private query.
module Caller.Feature (callerFlow) where

import Caller.Core
import Caller.InspectCaller (InspectCaller)
import Caller.Query (CallerIdentity)
import Service.EventModel

callerFlow :: FeatureAction
callerFlow = feature "Caller identity" do
  chapter "Inspect a verified subject" do
    slice "Inspect caller" do
      entity @CallerEntity do
        command @InspectCaller do
          produces @CallerEvent
    slice "Read caller identity" do
      query @CallerIdentity do
        readsFrom @CallerEntity do
          onEvent @CallerEvent
