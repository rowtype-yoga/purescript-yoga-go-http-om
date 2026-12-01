-- | Code that runs around routes: count or log requests, check credentials and answer before the
-- | route does, add headers to every response, time the route.
module Yoga.Go.HTTP.Om.Middleware
  ( Middleware(..)
  , withMiddleware
  , useMiddleware
  , aroundHandler
  , answerJSON
  , class WrapHandlers
  , wrapHandlers
  , class WrapHandlersRL
  , wrapHandlersRL
  ) where

import Prelude

import Data.Symbol (class IsSymbol)
import Effect (Effect)
import Foreign.Object as Object
import Go.IO (IO)
import Prim.Row as Row
import Prim.RowList as RL
import Record as Record
import Type.Proxy (Proxy(..))
import Yoga.Go.HTTP.Om.Route.Handler (Handler(..))
import Yoga.Go.HTTP.Om.Server (Reply, ReplyBody(..), RequestHandle, Server, aroundEveryRequest, aroundServing, sendingIO)
import Yoga.JSON (class WriteForeign, writeJSON)

-- | Gets the request and `serve`, which runs the route and returns once it has answered. Not
-- | calling `serve` means answering the request yourself.
-- |
-- | `outer <> inner` runs `outer` around `inner`.
newtype Middleware = Middleware (RequestHandle -> IO Unit -> IO Unit)

instance Semigroup Middleware where
  append (Middleware outer) (Middleware inner) = Middleware \request serve -> outer request (inner request serve)

instance Monoid Middleware where
  mempty = Middleware \_ serve -> serve

-- | Run the middleware around every handler of a record of them: a whole API, or the group of
-- | routes you register together.
withMiddleware :: forall handlers. WrapHandlers handlers => Middleware -> Record handlers -> Record handlers
withMiddleware = wrapHandlers

-- | Run the middleware around every request the server gets, the ones it answers itself (404, 405,
-- | 413, 415) included. Call it before `listen`.
useMiddleware :: Middleware -> Server -> Effect Unit
useMiddleware (Middleware around) = aroundEveryRequest around

-- | Run the middleware around one handler.
aroundHandler :: forall route ctx. Middleware -> Handler route ctx -> Handler route ctx
aroundHandler (Middleware around) (Handler runner) = Handler \dependencies -> wrapped (runner dependencies)
  where
  wrapped routeRunner = routeRunner { serving = aroundServing around routeRunner.serving }

-- | Answer with a status and the body's JSON, as a middleware that doesn't serve the route does.
answerJSON :: forall body. WriteForeign body => Int -> body -> RequestHandle -> IO Unit
answerJSON status body = sendingIO.reply reply
  where
  reply :: Reply
  reply = { status, headers: Object.empty, body: JSONBody (writeJSON body) }

class WrapHandlers (handlers :: Row Type) where
  wrapHandlers :: Middleware -> Record handlers -> Record handlers

instance (RL.RowToList handlers rl, WrapHandlersRL rl handlers) => WrapHandlers handlers where
  wrapHandlers = wrapHandlersRL (Proxy :: Proxy rl)

class WrapHandlersRL (rl :: RL.RowList Type) (handlers :: Row Type) where
  wrapHandlersRL :: Proxy rl -> Middleware -> Record handlers -> Record handlers

instance WrapHandlersRL RL.Nil handlers where
  wrapHandlersRL _ _ handlers = handlers

instance
  ( IsSymbol label
  , Row.Cons label (Handler route ctx) rest handlers
  , WrapHandlersRL tail handlers
  ) =>
  WrapHandlersRL (RL.Cons label (Handler route ctx) tail) handlers where
  wrapHandlersRL _ middleware handlers = handlers
    # Record.modify (Proxy :: Proxy label) (aroundHandler middleware)
    # wrapHandlersRL (Proxy :: Proxy tail) middleware
