-- | Exercise OAuth2 rate limits and caller isolation.
module OAuth2RateLimiterSpec (spec) where

import Auth.OAuth2.RateLimiter (RateLimitConfig (..), RateLimitResult (..), RateLimiter (..))
import Auth.OAuth2.RateLimiter qualified as RateLimiter
import Foundation.Prelude
import Task qualified
import Test.Hspec qualified as Hspec
import Text qualified


spec :: Hspec.Spec
spec = do
  Hspec.describe "OAuth2 rate limiter" do
    Hspec.it "allows two requests per key and supplies a retry interval when the quota is exhausted" do
      result <- Task.runResult do
        RateLimiter {checkLimit} <- RateLimiter.new RateLimitConfig {maxRequests = 2, windowSeconds = 3600}
        first <- checkLimit "first-caller"
        second <- checkLimit "first-caller"
        exhausted <- checkLimit "first-caller"
        independent <- checkLimit "second-caller"
        Task.yield (first, second, exhausted, independent)
      case result of
        Err problem -> Hspec.expectationFailure (Text.toLinkedList problem)
        Ok (first, second, exhausted, independent) -> do
          (first, second, independent) `Hspec.shouldBe` (Allowed, Allowed, Allowed)
          case exhausted of
            Allowed -> Hspec.expectationFailure "A third request for the same key exceeded its quota"
            Limited retryAfter -> retryAfter `Hspec.shouldSatisfy` (\seconds -> seconds >= 1 && seconds <= 3600)
