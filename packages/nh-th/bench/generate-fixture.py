#!/usr/bin/env python3
"""Generate the same 20 TH consumer modules for the base and split build."""

import argparse
from pathlib import Path


def generate_slice(number: int) -> str:
    suffix = f"{number:02}"
    return f"""{{-# LANGUAGE NoImplicitPrelude #-}}
-- | Exercise all three public TH markers for one consumer slice.
module Slice{suffix} where

import Config.Builder qualified as Builder
import Config.TH qualified as TH
import Core
import Decider qualified
import Service.AccessControl (AccessError)
import Service.Auth (RequestContext, UserClaims)

data SliceEntity{suffix} = SliceEntity{suffix}
type instance EventOf SliceEntity{suffix} = ()
instance Entity SliceEntity{suffix} where
  initialStateImpl = SliceEntity{suffix}
  updateImpl _ state = state

data SliceCommand{suffix}
  = SliceCommand{suffix} {{commandCode :: Int, commandLabel :: Maybe Text, commandCounts :: Array Int}}
  | ClearSlice{suffix}
type instance EntityOf SliceCommand{suffix} = SliceEntity{suffix}

getEntityId :: SliceCommand{suffix} -> Maybe Uuid
getEntityId _ = Nothing

decide :: SliceCommand{suffix} -> Maybe SliceEntity{suffix} -> RequestContext -> Decision ()
decide _ _ _ = Decider.acceptNew [()]

canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess _ = Nothing

canView :: Maybe UserClaims -> SliceQuery{suffix} -> Maybe AccessError
canView _ _ = Nothing

data SliceQuery{suffix}
  = SliceQuery{suffix} {{queryLabel :: Text, queryCount :: Maybe Int, queryActive :: Bool}}
  | SliceUnavailable{suffix}

deriveCommand ''SliceCommand{suffix}
deriveQuery ''SliceQuery{suffix} [''SliceEntity{suffix}]

TH.defineConfig "SliceConfig{suffix}"
  [ Builder.defaultsTo (42 :: Int) (Builder.doc "Slice size" (Builder.field @Int "size"))
  , Builder.defaultsTo ("default" :: Text) (Builder.doc "Slice label" (Builder.field @Text "label"))
  , Builder.secret (Builder.required (Builder.doc "API key" (Builder.field @Text "apiKey")))
  ]
"""


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    args.output.mkdir(parents=True, exist_ok=True)
    for number in range(1, 21):
        (args.output / f"Slice{number:02}.hs").write_text(generate_slice(number))
    imports = "\n".join(f"import Slice{number:02} ()" for number in range(1, 21))
    (args.output / "Fixture.hs").write_text(
        "-- | Compile all twenty independent consumer modules in one invocation.\n"
        f"module Fixture where\n\n{imports}\n"
    )


if __name__ == "__main__":
    main()
