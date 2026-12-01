module Yoga.Go.HTTP.Om.Route.ReadsFields
  ( class ReadsFields
  , readsFieldsOf
  , readsFields
  , class ReadsFieldsRL
  , readsFieldsRL
  ) where

import Prim.RowList (class RowToList, RowList)
import Prim.RowList as RL
import Type.Proxy (Proxy(..))

-- | Whether a route reads a part of the request (its path captures, query, headers or cookies):
-- | it does when the part's row names a field. A route that reads none of a part never has the
-- | server collect it.
class ReadsFields (fields :: Row Type) where
  readsFieldsOf :: Proxy fields -> Boolean

instance (RowToList fields rl, ReadsFieldsRL rl) => ReadsFields fields where
  readsFieldsOf _ = readsFieldsRL (Proxy :: Proxy rl)

readsFields :: forall @fields. ReadsFields fields => Boolean
readsFields = readsFieldsOf (Proxy :: Proxy fields)

class ReadsFieldsRL (rl :: RowList Type) where
  readsFieldsRL :: Proxy rl -> Boolean

instance ReadsFieldsRL RL.Nil where
  readsFieldsRL _ = false

else instance ReadsFieldsRL (RL.Cons name ty tail) where
  readsFieldsRL _ = true
