module Yoga.Go.HTTP.Om.Route.InvalidField
  ( InvalidField
  , invalidFields
  ) where

import Prelude

import Data.Array as Array
import Data.String as String
import Foreign (ForeignError(..), MultipleErrors)

-- | One entry of a 400's `details`: where in the request, and what was wrong there.
type InvalidField = { field :: String, error :: String }

-- | Decoding errors of the value at `field`, one entry each, at the JSON path they happened at:
-- | `body.items[2].name`, "expected Int, got undefined".
invalidFields :: String -> MultipleErrors -> Array InvalidField
invalidFields field errors = Array.fromFoldable errors <#> invalidField field

invalidField :: String -> ForeignError -> InvalidField
invalidField field = case _ of
  ErrorAtProperty name inner -> invalidField (field <> "." <> name) inner
  ErrorAtIndex index inner -> invalidField (field <> "[" <> show index <> "]") inner
  TypeMismatch expected actual -> { field, error: "expected " <> expected <> ", got " <> String.toLower actual }
  ForeignError message -> { field, error: message }
