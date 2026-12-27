-- | Include the shared core specifications in this focused suite.
module SharedCoreSpec (spec) where

import ArraySpec qualified
import BytesSpec qualified
import Command.FromSchemaSpec qualified
import ConcurrentMapSpec qualified
import Core.RecordSpec qualified
import CryptoSpec qualified
import DeciderSpec qualified
import DecimalSpec qualified
import DirectorySpec qualified
import ErasableSpec qualified
import EventVariantOfSpec qualified
import Http.ClientRawSpec qualified
import Http.ClientSpec qualified
import IntSpec qualified
import OutboundIntegrationSpec qualified
import Schema.JsonSchemaSpec qualified
import Schema.OpenApiSpec qualified
import SchemaSpec qualified
import Service.Transport.Web.SwaggerUISpec qualified
import SetSpec qualified
import StreamSpec qualified
import SubprocessSpec qualified
import TaskSpec qualified
import Test.AppSpec.AppSpecSpec qualified
import Test.AppSpec.VerifySpec qualified
import TextSpec qualified
import UuidSpec qualified
import Test.Hspec (Spec)
import Test.Hspec qualified as Hspec


spec :: Spec
spec = do
  Hspec.describe "Array" ArraySpec.spec
  Hspec.describe "Bytes" BytesSpec.spec
  Hspec.describe "Command.FromSchema" Command.FromSchemaSpec.spec
  Hspec.describe "ConcurrentMap" ConcurrentMapSpec.spec
  Hspec.describe "Record" Core.RecordSpec.spec
  Hspec.describe "Crypto" CryptoSpec.spec
  Hspec.describe "Erasable" ErasableSpec.spec
  Hspec.describe "Decider" DeciderSpec.spec
  Hspec.describe "Decimal" DecimalSpec.spec
  Hspec.describe "Directory" DirectorySpec.spec
  Hspec.describe "Uuid" UuidSpec.spec
  Hspec.describe "EventVariantOf" EventVariantOfSpec.spec
  Hspec.describe "Http.Client" Http.ClientSpec.spec
  Hspec.describe "Http.ClientRaw" Http.ClientRawSpec.spec
  Hspec.describe "Int" IntSpec.spec
  Hspec.describe "OutboundIntegration" OutboundIntegrationSpec.spec
  Hspec.describe "Schema" SchemaSpec.spec
  Hspec.describe "Schema.OpenApi" Schema.OpenApiSpec.spec
  Hspec.describe "Schema.JsonSchema" Schema.JsonSchemaSpec.spec
  Hspec.describe "Service.Transport.Web.SwaggerUI" Service.Transport.Web.SwaggerUISpec.spec
  Hspec.describe "Set" SetSpec.spec
  Hspec.describe "Stream" StreamSpec.spec
  Hspec.describe "Subprocess" SubprocessSpec.spec
  Hspec.describe "Test.AppSpec.AppSpec" Test.AppSpec.AppSpecSpec.spec
  Hspec.describe "Test.AppSpec.Verify" Test.AppSpec.VerifySpec.spec
  Hspec.describe "Task" TaskSpec.spec
  Hspec.describe "Text" TextSpec.spec
