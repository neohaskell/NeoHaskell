-- | Exercise HTTP JSON requests and decoding against a local endpoint.
module HttpJsonClientSpec (spec) where

import Array qualified
import Foundation.Prelude
import Http.Client (Response (..))
import Http.Client qualified as Client
import Network.HTTP.Types qualified as HttpTypes
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Prelude qualified
import Task qualified
import Test.Hspec qualified as Hspec
import Text qualified


spec :: Hspec.Spec
spec = do
  Hspec.describe "HTTP JSON client" do
    Hspec.it "sends a JSON POST and returns the decoded body, status, and response header" do
      let settings = Warp.defaultSettings |> Warp.setHost "127.0.0.1"
      Warp.testWithApplicationSettings settings (Prelude.pure bookingEndpoint) \port -> do
        let request =
              Client.request
                |> Client.withUrl [fmt|http://127.0.0.1:#{port}/bookings|]
                |> Client.addHeader "X-Booking-Mode" "reserve"
        result <- Client.post @Text request ("one mug" :: Text) |> Task.runResult
        case result of
          Err problem -> Hspec.expectationFailure (Prelude.show problem)
          Ok (response :: Response Text) -> do
            response.statusCode `Hspec.shouldBe` 201
            response.body `Hspec.shouldBe` "booked"
            let headers = response.headers |> Array.map (\(name, value) -> (Text.toLower name, value))
            Prelude.lookup "x-booking-state" (Array.toLinkedList headers) `Hspec.shouldBe` (Just "reserved")


bookingEndpoint :: Wai.Application
bookingEndpoint request respond = do
  body <- Wai.strictRequestBody request
  let headers = Wai.requestHeaders request
  let matches =
        Wai.requestMethod request == HttpTypes.methodPost
          && Wai.rawPathInfo request == "/bookings"
          && Prelude.lookup HttpTypes.hContentType headers == Just "application/json; charset=utf-8"
          && Prelude.lookup "X-Booking-Mode" headers == Just "reserve"
          && body == "\"one mug\""
  if matches
    then respond (Wai.responseLBS HttpTypes.status201 [(HttpTypes.hContentType, "application/json"), ("X-Booking-State", "reserved")] "\"booked\"")
    else respond (Wai.responseLBS HttpTypes.status400 [(HttpTypes.hContentType, "application/json")] "\"unexpected request\"")
