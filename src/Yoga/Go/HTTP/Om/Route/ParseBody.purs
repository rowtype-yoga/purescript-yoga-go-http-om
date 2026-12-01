module Yoga.Go.HTTP.Om.Route.ParseBody
  ( class ParseBody
  , parseBody
  , requestBodyKind
  ) where

import Prelude

import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Foreign (Foreign)
import Type.Proxy (Proxy)
import Yoga.Go.HTTP.Om.Route.InvalidField (InvalidField, invalidFields)
import Yoga.Go.HTTP.Om.Server (BodyKind(..))
import Yoga.HTTP.API.Route.Encoding (JSON, FormData, NoBody, PlainText)
import Yoga.JSON (class ReadForeign, read, readJSON)

-- | Decodes a request body, or says which of its fields didn't decode.
class ParseBody (encoding :: Type) (body :: Type) | encoding -> body where
  requestBodyKind :: Proxy encoding -> BodyKind
  parseBody :: Proxy encoding -> Boolean -> Foreign -> Either (Array InvalidField) body

instance ParseBody NoBody Unit where
  requestBodyKind _ = NoRequestBody
  parseBody _ _ _ = Right unit

instance ParseBody PlainText String where
  requestBodyKind _ = TextRequestBody
  parseBody _ present body = whenPresent present (readBody body)

instance ReadForeign a => ParseBody (JSON a) a where
  requestBodyKind _ = JSONRequestBody
  parseBody _ present body = whenPresent present (readBody body >>= readJSONBody)

instance ReadForeign a => ParseBody (FormData a) a where
  requestBodyKind _ = FormRequestBody
  parseBody _ present body = whenPresent present (readBody body)

instance ReadForeign (Record row) => ParseBody (Record row) (Record row) where
  requestBodyKind _ = JSONRequestBody
  parseBody _ present body = whenPresent present (readBody body >>= readJSONBody)

whenPresent :: forall body. Boolean -> Either (Array InvalidField) body -> Either (Array InvalidField) body
whenPresent present parsed
  | present = parsed
  | otherwise = Left [ { field: "body", error: "Request body is required" } ]

readBody :: forall a. ReadForeign a => Foreign -> Either (Array InvalidField) a
readBody body = read body # lmap (invalidFields "body")

readJSONBody :: forall a. ReadForeign a => String -> Either (Array InvalidField) a
readJSONBody source = readJSON source # lmap (invalidFields "body")
