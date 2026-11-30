module Yoga.Go.HTTP.Om.Route.HandleResponse
  ( class HandleResponse
  , handleResponse
  , class HandleResponseRL
  , handleResponseRL
  , class EncodeBody
  , encodeBody
  ) where

import Prelude

import Data.Newtype (un)
import Data.Symbol (class IsSymbol)
import Data.Variant (Variant)
import Data.Variant as Variant
import Prim.Row (class Cons, class Lacks)
import Prim.RowList (class RowToList, RowList)
import Prim.RowList as RL
import Type.Proxy (Proxy(..))
import Yoga.HTTP.API.Route.Response (Response(..))
import Yoga.HTTP.API.Route.StatusCode (StatusCode(..), class StatusCodeMap, statusCodeFor)
import Yoga.JSON (class WriteForeign, writeImpl, writeJSON)
import Yoga.Go.HTTP.Om.Route.SetHeaders (class SetHeaders, setHeaders)
import Yoga.Go.HTTP.Om.Server (Reply, ReplyBody(..))

class HandleResponse (respVariant :: Row Type) where
  handleResponse :: Proxy respVariant -> Variant respVariant -> Reply

instance (RowToList respVariant rl, HandleResponseRL rl respVariant) => HandleResponse respVariant where
  handleResponse _ = handleResponseRL (Proxy :: Proxy rl)

class HandleResponseRL (rl :: RowList Type) (respVariant :: Row Type) | rl -> respVariant where
  handleResponseRL :: Proxy rl -> Variant respVariant -> Reply

instance HandleResponseRL RL.Nil () where
  handleResponseRL _ = Variant.case_

instance
  ( IsSymbol label
  , StatusCodeMap label
  , SetHeaders headers
  , HandleResponseRL tail rest
  , Cons label (Response headers Unit) rest respVariant
  , Lacks label rest
  ) =>
  HandleResponseRL (RL.Cons label (Response headers Unit) tail) respVariant where
  handleResponseRL _ = Variant.on (Proxy :: Proxy label) reply (handleResponseRL (Proxy :: Proxy tail))
    where
    reply :: Response headers Unit -> Reply
    reply (Response response) = { status, headers: setHeaders response.headers, body: NoBody }

    status = un StatusCode (statusCodeFor (Proxy :: Proxy label))

else instance
  ( IsSymbol label
  , StatusCodeMap label
  , SetHeaders headers
  , EncodeBody body
  , HandleResponseRL tail rest
  , Cons label (Response headers body) rest respVariant
  , Lacks label rest
  ) =>
  HandleResponseRL (RL.Cons label (Response headers body) tail) respVariant where
  handleResponseRL _ = Variant.on (Proxy :: Proxy label) reply (handleResponseRL (Proxy :: Proxy tail))
    where
    reply :: Response headers body -> Reply
    reply (Response response) = { status, headers: setHeaders response.headers, body: encodeBody response.body }

    status = un StatusCode (statusCodeFor (Proxy :: Proxy label))

-- | A response body as a reply sends it. A record or an array is always an object or an array of
-- | JSON, so it is written to JSON text at once, which the Go backend writes straight from the
-- | value when its instances are Yoga.JSON's own; any other body goes as its foreign value.
class EncodeBody body where
  encodeBody :: body -> ReplyBody

instance WriteForeign (Record row) => EncodeBody (Record row) where
  encodeBody = JSONBody <<< writeJSON

else instance WriteForeign (Array element) => EncodeBody (Array element) where
  encodeBody = JSONBody <<< writeJSON

else instance WriteForeign body => EncodeBody body where
  encodeBody = ValueBody <<< writeImpl
