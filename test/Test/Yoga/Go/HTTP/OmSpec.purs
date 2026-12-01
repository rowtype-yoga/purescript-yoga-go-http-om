module Test.Yoga.Go.HTTP.OmSpec where

import Prelude

import Data.Array as Array
import Data.Either (either)
import Data.Traversable (sequence)
import Data.Maybe (Maybe(..))
import Data.Newtype (un)
import Foreign (unsafeToForeign)
import Foreign.Object as Object
import Data.String as String
import Control.Parallel (parSequence_, parTraverse)
import Data.DateTime.Instant (diff)
import Data.Time.Duration (Milliseconds(..))
import Effect.Aff (Aff, bracket)
import Effect.Now (now)
import Effect.Aff as Aff
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (error, throw)
import Go.Net.HTTP (ClientResponse, Header, HeaderName(..), HeaderValue(..), Method(..), Status(..), URL(..))
import Go.Net.HTTP as HTTP
import Test.Spec (Spec, around, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)
import Yoga.Go.HTTP.Om.API (registerAPI, registerAPIWith)
import Data.Tuple.Nested ((/\))
import Go.IO (IO, threadDelay, throwIO, toAff)
import Go.IO.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Yoga.Go.HTTP.Om.Middleware (Middleware(..), answerJSON, useMiddleware, withMiddleware)
import Yoga.Go.HTTP.Om.Route (GET, POST, Handler, Route, handle, handleAff, reject, respond, respondNoContent, respondWith)
import Yoga.Go.HTTP.OmIO (liftIO)
import Yoga.Go.HTTP.Om.Server (BodyKind(..), BodyLimit(..), Host(..), Port(..), RequestData, RequestHandle, Server, addRoute, closeAff, createServer, defaultServerOptions, listenAff, requestCookies, requestData, requestHeader, requestMethod, requestPath, requestPathParams, responseStatus, sendResponse, setResponseHeader)
import Yoga.HTTP.API.Path (Required, type (/), type (:), type (:?))
import Yoga.HTTP.API.Route.Encoding (FormData, JSON, PlainText)
import Yoga.Om (ask)

type User = { id :: Int, name :: String }

type GetUserRoute = Route GET
  ("users" / "id" : Int)
  {}
  ( ok :: { body :: User }
  , notFound :: { body :: { error :: String } }
  )

type CreateUserRoute = Route POST
  "users"
  { body :: JSON { name :: String } }
  (created :: { body :: User })

type RepeatRoute = Route GET
  ("repeat" :? { tag :: Required (Array String) })
  {}
  (ok :: { body :: String })

type ContextRoute = Route GET
  "context"
  { headers :: { xrequest :: String }
  , cookies :: { session :: String }
  }
  (ok :: { body :: String })

type NumberRoute = Route GET
  ("numbers" / "id" : Int)
  {}
  (ok :: { body :: String })

type LatestRoute = Route GET
  ("numbers" / "latest")
  {}
  (ok :: { body :: String })

type PlainRoute = Route POST
  "plain"
  { body :: PlainText }
  (ok :: { body :: String })

type FormRoute = Route POST
  "form"
  { body :: FormData { name :: String, tag :: Array String } }
  (ok :: { body :: String })

type ResponseRoute = Route GET
  "response"
  {}
  (created :: { headers :: { "x-test" :: String }, body :: String })

type NoContentRoute = Route POST
  "no-content"
  {}
  (noContent :: {})

type NotModifiedRoute = Route GET
  "not-modified"
  {}
  (notModified :: {})

type SlowRoute = Route GET
  ("slow" / "id" : Int)
  {}
  (ok :: { body :: String })

type CrashRoute = Route GET
  "crash"
  {}
  (ok :: { body :: String })

type TeamRoute = Route GET
  "team"
  {}
  (ok :: { body :: Array Member })

type Member = { id :: Int, name :: String, nickname :: Maybe String }

type TaskRoute = Route POST
  "tasks"
  { body :: JSON Task }
  (created :: { body :: String })

type Task = { title :: String, priority :: Int, steps :: Array { name :: String } }

taskHandler :: Handler TaskRoute ()
taskHandler = handle do
  { body } <- ask
  respond @"created" body.title

type DependencyRoute = Route GET
  "dependency"
  {}
  (ok :: { body :: String })

type API =
  { getUser :: GetUserRoute
  , createUser :: CreateUserRoute
  , repeat :: RepeatRoute
  , context :: ContextRoute
  , number :: NumberRoute
  , zLatest :: LatestRoute
  , plain :: PlainRoute
  , form :: FormRoute
  , response :: ResponseRoute
  , noContent :: NoContentRoute
  , notModified :: NotModifiedRoute
  , crash :: CrashRoute
  , slow :: SlowRoute
  , team :: TeamRoute
  , task :: TaskRoute
  }

type DependencyAPI = { dependency :: DependencyRoute }

getUserHandler :: Handler GetUserRoute ()
getUserHandler = handle do
  { path } <- ask
  if path.id == 42 then respond @"ok" { id: path.id, name: "Alice" }
  else reject @"notFound" { error: "missing:" <> show path.id }

createUserHandler :: Handler CreateUserRoute ()
createUserHandler = handle do
  { body } <- ask
  respond @"created" { id: 7, name: body.name }

repeatHandler :: Handler RepeatRoute ()
repeatHandler = handle do
  { query } <- ask
  respond @"ok" (String.joinWith "|" query.tag)

contextHandler :: Handler ContextRoute ()
contextHandler = handle do
  { headers, cookies } <- ask
  respond @"ok" (headers.xrequest <> ":" <> cookies.session)

numberHandler :: Handler NumberRoute ()
numberHandler = handle do
  { path } <- ask
  respond @"ok" (show path.id)

latestHandler :: Handler LatestRoute ()
latestHandler = handle (respond @"ok" "latest")

plainHandler :: Handler PlainRoute ()
plainHandler = handle do
  { body } <- ask
  respond @"ok" body

formHandler :: Handler FormRoute ()
formHandler = handle do
  { body } <- ask
  respond @"ok" (body.name <> ":" <> String.joinWith "|" body.tag)

responseHandler :: Handler ResponseRoute ()
responseHandler = handle (respondWith @"created" { "x-test": "present" } "created")

noContentHandler :: Handler NoContentRoute ()
noContentHandler = handle respondNoContent

notModifiedHandler :: Handler NotModifiedRoute ()
notModifiedHandler = handle (reject @"notModified" unit)

slowHandler :: Handler SlowRoute ()
slowHandler = handle do
  { path } <- ask
  liftIO (threadDelay (Milliseconds 100.0))
  respond @"ok" (show path.id)

crashHandler :: Handler CrashRoute ()
crashHandler = handle do
  liftIO (throwIO (error "boom") :: IO Unit)
  respond @"ok" "unreachable"

teamHandler :: Handler TeamRoute ()
teamHandler = handle (respond @"ok" [ { id: 1, name: "Alice", nickname: Nothing }, { id: 2, name: "Robert", nickname: Just "Bob" } ])

dependencyHandler :: Handler DependencyRoute (prefix :: String)
dependencyHandler = handle do
  { prefix } <- ask
  respond @"ok" (prefix <> "-injected")

type AffUserRoute = Route GET
  ("aff" / "users" / "id" : Int)
  {}
  ( ok :: { body :: User }
  , notFound :: { body :: { error :: String } }
  )

type AffSlowRoute = Route GET
  ("aff" / "slow" / "id" : Int)
  {}
  (ok :: { body :: String })

type AffCrashRoute = Route GET
  ("aff" / "crash")
  {}
  (ok :: { body :: String })

type AffDependencyRoute = Route GET
  ("aff" / "dependency")
  {}
  (ok :: { body :: String })

type AffAPI =
  { affUser :: AffUserRoute
  , affSlow :: AffSlowRoute
  , affCrash :: AffCrashRoute
  }

type AffDependencyAPI = { affDependency :: AffDependencyRoute }

affUserHandler :: Handler AffUserRoute ()
affUserHandler = handleAff do
  { path } <- ask
  if path.id == 42 then respond @"ok" { id: path.id, name: "Alice" }
  else reject @"notFound" { error: "missing:" <> show path.id }

affSlowHandler :: Handler AffSlowRoute ()
affSlowHandler = handleAff do
  { path } <- ask
  liftAff (Aff.delay (Milliseconds 100.0))
  respond @"ok" (show path.id)

affCrashHandler :: Handler AffCrashRoute ()
affCrashHandler = handleAff do
  liftAff (Aff.throwError (error "boom") :: Aff Unit)
  respond @"ok" "unreachable"

affDependencyHandler :: Handler AffDependencyRoute (prefix :: String)
affDependencyHandler = handleAff do
  { prefix } <- ask
  respond @"ok" (prefix <> "-injected")

type LateRoute = Route GET
  "late"
  {}
  (ok :: { body :: String })

type LateAPI = { late :: LateRoute }

lateHandler :: Handler LateRoute ()
lateHandler = handle (respond @"ok" "added while serving")

type GuardedRoute = Route GET
  ("guarded" / "id" : Int)
  {}
  (ok :: { body :: String })

type GuardedAffRoute = Route GET
  ("guarded" / "aff")
  {}
  (ok :: { body :: String })

type GuardedAPI = { guarded :: GuardedRoute, guardedAff :: GuardedAffRoute }

guardedHandler :: Handler GuardedRoute ()
guardedHandler = handle do
  { path } <- ask
  respond @"ok" ("guarded " <> show path.id)

guardedAffHandler :: Handler GuardedAffRoute ()
guardedAffHandler = handleAff do
  liftAff (Aff.delay (Milliseconds 20.0))
  respond @"ok" "guarded aff"

-- | Every response gets the header, the 401s of `requireApiKey` too.
guardMiddleware :: IORef Int -> IORef (Array String) -> Middleware
guardMiddleware requests answers = poweredBy <> countRequests requests <> logAnswers answers <> requireApiKey

poweredBy :: Middleware
poweredBy = Middleware \request serve -> do
  setResponseHeader "x-powered-by" "googoo" request
  serve

countRequests :: IORef Int -> Middleware
countRequests requests = Middleware \_ serve -> do
  atomicModifyIORef' requests \count -> (count + 1) /\ unit
  serve

-- | Remembers how each request was answered, once it was.
logAnswers :: IORef (Array String) -> Middleware
logAnswers answers = Middleware \request serve -> do
  serve
  answeredWith <- responseStatus request
  atomicModifyIORef' answers \logged -> (logged <> [ line request answeredWith ]) /\ unit
  where
  line request answeredWith = requestMethod request <> " " <> requestPath request <> " " <> show answeredWith

requireApiKey :: Middleware
requireApiKey = Middleware \request serve ->
  if requestHeader "X-Api-Key" request == Just "secret" then serve
  else answerJSON 401 { error: "unauthorized" } request

-- | Answers with the parts of the request it was given, one per line.
answerWithParts :: RequestHandle -> IO Unit
answerWithParts request = sendResponse 200 Object.empty (unsafeToForeign (describeParts (requestData request))) request

-- | Answers with the path capture and the session cookie, read one part at a time.
answerWithCookie :: RequestHandle -> IO Unit
answerWithCookie request = sendResponse 200 Object.empty (unsafeToForeign answer) request
  where
  answer = show (Object.lookup "id" (requestPathParams request)) <> " " <> show (Object.lookup "session" (requestCookies request))

describeParts :: RequestData -> String
describeParts { pathParams, query, headers, cookies } = String.joinWith "\n"
  [ "path " <> show (Object.lookup "id" pathParams)
  , "query " <> show (Object.keys query)
  , "host " <> show (Object.member "host" headers)
  , "cookies " <> show (Object.lookup "session" cookies)
  ]

type Fixture = { baseUrl :: String, server :: Server, requests :: IORef Int, answers :: IORef (Array String) }

withServer :: forall a. (Fixture -> Aff a) -> Aff a
withServer test = bracket acquire (closeAff <<< _.server) (test <<< _.fixture)
  where
  acquire = do
    server <- liftEffect do
      value <- createServer (defaultServerOptions { maxBodyBytes = BodyLimit 1024 })
      registerAPI @API
        { getUser: getUserHandler
        , createUser: createUserHandler
        , repeat: repeatHandler
        , context: contextHandler
        , number: numberHandler
        , zLatest: latestHandler
        , plain: plainHandler
        , form: formHandler
        , response: responseHandler
        , noContent: noContentHandler
        , notModified: notModifiedHandler
        , crash: crashHandler
        , slow: slowHandler
        , team: teamHandler
        , task: taskHandler
        }
        value
      pure value
    liftEffect (addRoute "GET" "/parts/:id" NoRequestBody answerWithParts server)
    liftEffect (addRoute "GET" "/cookie/:id" NoRequestBody answerWithCookie server)
    liftEffect (registerAPIWith @DependencyAPI { prefix: "deps" } { dependency: dependencyHandler } server)
    liftEffect (registerAPI @AffAPI { affUser: affUserHandler, affSlow: affSlowHandler, affCrash: affCrashHandler } server)
    liftEffect (registerAPIWith @AffDependencyAPI { prefix: "aff" } { affDependency: affDependencyHandler } server)
    requests <- newIORef 0 # toAff
    answers <- newIORef [] # toAff
    let guarded = withMiddleware (guardMiddleware requests answers) { guarded: guardedHandler, guardedAff: guardedAffHandler }
    registerAPI @GuardedAPI guarded server # liftEffect
    address <- listenAff { host: Host "127.0.0.1", port: Port 0 } server
    pure { server, fixture: { baseUrl: "http://127.0.0.1:" <> show (un Port address.port), server, requests, answers } }

-- | A server with only the user routes, whose every request goes through the middleware.
withServerUsing :: forall a. Middleware -> (Fixture -> Aff a) -> Aff a
withServerUsing middleware test = bracket acquire (closeAff <<< _.server) test
  where
  acquire = do
    server <- createServer (defaultServerOptions { maxBodyBytes = BodyLimit 1024 }) # liftEffect
    registerAPI @UserAPI { getUser: getUserHandler, createUser: createUserHandler } server # liftEffect
    useMiddleware middleware server # liftEffect
    address <- listenAff { host: Host "127.0.0.1", port: Port 0 } server
    requests <- newIORef 0 # toAff
    answers <- newIORef [] # toAff
    pure { baseUrl: "http://127.0.0.1:" <> show (un Port address.port), server, requests, answers }

type UserAPI = { getUser :: GetUserRoute, createUser :: CreateUserRoute }

poweredByHeader :: ClientResponse -> Maybe HeaderValue
poweredByHeader = HTTP.responseHeader (HeaderName "x-powered-by")

addLateRoute :: Fixture -> Aff Unit
addLateRoute fixture = registerAPI @LateAPI { late: lateHandler } fixture.server # liftEffect

get :: Fixture -> String -> Aff ClientResponse
get fixture route = send fixture "GET" route [] ""

post :: Fixture -> String -> String -> Array Header -> Aff ClientResponse
post fixture route body headers = send fixture "POST" route headers body

send :: Fixture -> String -> String -> Array Header -> String -> Aff ClientResponse
send fixture method route headers body = do
  let request = (HTTP.clientRequest (Method method) (URL (fixture.baseUrl <> route))) { headers = headers, body = body }
  HTTP.send request >>= either (liftEffect <<< throw <<< show) pure

apiKey :: String -> Header
apiKey value = { name: HeaderName "x-api-key", value: HeaderValue value }

contentType :: String -> Header
contentType value = { name: HeaderName "Content-Type", value: HeaderValue value }

status :: ClientResponse -> Int
status = un Status <<< HTTP.status

spec :: Spec Unit
spec = around withServer
  ( describe "Go HTTP typed adapter" do
      describe "typed routes" do
        it "answers a path capture with JSON" \fixture -> do
          response <- get fixture "/users/42"
          status response `shouldEqual` 200
          HTTP.responseBody response `shouldEqual` "{\"name\":\"Alice\",\"id\":42}"
          HTTP.responseHeader (HeaderName "content-type") response `shouldEqual` Just (HeaderValue "application/json; charset=utf-8")

        it "answers a rejection with its status and body" \fixture -> do
          response <- get fixture "/users/9"
          status response `shouldEqual` 404
          HTTP.responseBody response `shouldEqual` "{\"error\":\"missing:9\"}"

        it "decodes a JSON request body" \fixture -> do
          response <- post fixture "/users" "{\"name\":\"Ada\"}" [ contentType "application/json" ]
          status response `shouldEqual` 201
          HTTP.responseBody response `shouldEqual` "{\"name\":\"Ada\",\"id\":7}"

      describe "typed request decoding" do
        it "preserves repeated query values" \fixture -> do
          response <- get fixture "/repeat?tag=first&tag=second&tag="
          status response `shouldEqual` 200
          HTTP.responseBody response `shouldEqual` "first|second|"

        it "decodes headers and percent-encoded cookies" \fixture -> do
          response <- send fixture "GET" "/context"
            [ { name: HeaderName "xrequest", value: HeaderValue "req-7" }
            , { name: HeaderName "cookie", value: HeaderValue "session=hello%20world" }
            ]
            ""
          status response `shouldEqual` 200
          HTTP.responseBody response `shouldEqual` "req-7:hello world"

        it "decodes plain text bodies" \fixture -> do
          response <- post fixture "/plain" "こんにちは" [ contentType "text/plain" ]
          status response `shouldEqual` 200
          HTTP.responseBody response `shouldEqual` "こんにちは"

        it "prefers literal routes over capture routes" \fixture -> do
          response <- get fixture "/numbers/latest"
          status response `shouldEqual` 200
          HTTP.responseBody response `shouldEqual` "latest"

        it "decodes repeated URL-encoded form fields" \fixture -> do
          response <- post fixture "/form" "name=Ada&tag=compiler&tag=math" [ contentType "application/x-www-form-urlencoded" ]
          status response `shouldEqual` 200
          HTTP.responseBody response `shouldEqual` "Ada:compiler|math"

      describe "typed responses" do
        it "sets mapped status and typed response headers" \fixture -> do
          response <- get fixture "/response"
          status response `shouldEqual` 201
          HTTP.responseHeader (HeaderName "x-test") response `shouldEqual` Just (HeaderValue "present")
          HTTP.responseBody response `shouldEqual` "created"

        it "sends an array of records as JSON and a string as plain text" \fixture -> do
          team <- get fixture "/team"
          plain <- get fixture "/numbers/latest"
          HTTP.responseBody team `shouldEqual` "[{\"name\":\"Alice\",\"id\":1},{\"nickname\":\"Bob\",\"name\":\"Robert\",\"id\":2}]"
          HTTP.responseHeader (HeaderName "content-type") team `shouldEqual` Just (HeaderValue "application/json; charset=utf-8")
          HTTP.responseHeader (HeaderName "content-type") plain `shouldEqual` Just (HeaderValue "text/plain; charset=utf-8")

        it "sends bodyless 204 and 304 responses" \fixture -> do
          noContent <- post fixture "/no-content" "" []
          notModified <- get fixture "/not-modified"
          status noContent `shouldEqual` 204
          HTTP.responseBody noContent `shouldEqual` ""
          status notModified `shouldEqual` 304
          HTTP.responseBody notModified `shouldEqual` ""

        it "injects handler dependencies through registerAPIWith" \fixture -> do
          response <- get fixture "/dependency"
          status response `shouldEqual` 200
          HTTP.responseBody response `shouldEqual` "deps-injected"

      describe "concurrency" do
        it "serves requests whose handlers wait at the same time" \fixture -> do
          started <- liftEffect now
          bodies <- parTraverse (\id -> HTTP.responseBody <$> get fixture ("/slow/" <> show id)) (Array.range 1 20)
          finished <- liftEffect now
          bodies `shouldEqual` map show (Array.range 1 20)
          (diff finished started :: Milliseconds) `shouldSatisfy` (_ < Milliseconds 1000.0)

        it "serves a route added while it answers other requests" \fixture -> do
          parSequence_ ([ addLateRoute fixture ] <> Array.replicate 20 (void (get fixture "/users/42")))
          response <- get fixture "/late"
          status response `shouldEqual` 200
          HTTP.responseBody response `shouldEqual` "added while serving"

      describe "Aff handlers" do
        it "answers a path capture with JSON and a rejection with its status" \fixture -> do
          found <- get fixture "/aff/users/42"
          missing <- get fixture "/aff/users/9"
          status found `shouldEqual` 200
          HTTP.responseBody found `shouldEqual` "{\"name\":\"Alice\",\"id\":42}"
          HTTP.responseHeader (HeaderName "content-type") found `shouldEqual` Just (HeaderValue "application/json; charset=utf-8")
          status missing `shouldEqual` 404
          HTTP.responseBody missing `shouldEqual` "{\"error\":\"missing:9\"}"

        it "answers a parse failure with 400" \fixture -> do
          response <- get fixture "/aff/users/not-an-int"
          status response `shouldEqual` 400

        it "injects dependencies through registerAPIWith" \fixture -> do
          response <- get fixture "/aff/dependency"
          HTTP.responseBody response `shouldEqual` "aff-injected"

        it "converts an exception to 500" \fixture -> do
          response <- get fixture "/aff/crash"
          status response `shouldEqual` 500
          HTTP.responseBody response `shouldEqual` "Internal Server Error"

        it "runs handlers that wait at the same time" \fixture -> do
          started <- liftEffect now
          bodies <- parTraverse (\id -> HTTP.responseBody <$> get fixture ("/aff/slow/" <> show id)) (Array.range 1 20)
          finished <- liftEffect now
          bodies `shouldEqual` map show (Array.range 1 20)
          (diff finished started :: Milliseconds) `shouldSatisfy` (_ < Milliseconds 1000.0)

      describe "middleware" do
        it "serves a request that passes every middleware" \fixture -> do
          response <- send fixture "GET" "/guarded/7" [ apiKey "secret" ] ""
          status response `shouldEqual` 200
          HTTP.responseBody response `shouldEqual` "guarded 7"
          HTTP.responseHeader (HeaderName "x-powered-by") response `shouldEqual` Just (HeaderValue "googoo")

        it "answers 401 from the middleware without serving the route" \fixture -> do
          response <- get fixture "/guarded/7"
          status response `shouldEqual` 401
          HTTP.responseBody response `shouldEqual` "{\"error\":\"unauthorized\"}"
          HTTP.responseHeader (HeaderName "x-powered-by") response `shouldEqual` Just (HeaderValue "googoo")

        it "counts and logs the answers of IO and Aff routes once they are sent" \fixture -> do
          _ <- send fixture "GET" "/guarded/1" [ apiKey "secret" ] ""
          _ <- get fixture "/guarded/2"
          _ <- send fixture "GET" "/guarded/aff" [ apiKey "secret" ] ""
          requests <- readIORef fixture.requests # toAff
          answers <- readIORef fixture.answers # toAff
          requests `shouldEqual` 3
          answers `shouldEqual` [ "GET /guarded/1 200", "GET /guarded/2 401", "GET /guarded/aff 200" ]

        it "leaves routes registered without it alone" \fixture -> do
          response <- get fixture "/users/42"
          requests <- readIORef fixture.requests # toAff
          HTTP.responseHeader (HeaderName "x-powered-by") response `shouldEqual` Nothing
          requests `shouldEqual` 0

        it "runs middleware for the whole server around the answers the server gives itself" \_ -> do
          answers <- newIORef [] # toAff
          withServerUsing (poweredBy <> logAnswers answers) \everywhere -> do
            responses <- sequence
              [ get everywhere "/nowhere"
              , send everywhere "DELETE" "/users" [] ""
              , post everywhere "/users" (String.joinWith "" (Array.replicate 2000 "x")) [ contentType "application/json" ]
              , post everywhere "/users" "{}" [ contentType "text/plain" ]
              , post everywhere "/users" "{\"name\":\"Ada\"}" [ contentType "application/json" ]
              ]
            map status responses `shouldEqual` [ 404, 405, 413, 415, 201 ]
            map poweredByHeader responses `shouldEqual` Array.replicate 5 (Just (HeaderValue "googoo"))
          logged <- readIORef answers # toAff
          logged `shouldEqual` [ "GET /nowhere 404", "DELETE /users 405", "POST /users 413", "POST /users 415", "POST /users 201" ]

      describe "low-level routes" do
        it "reads every part of the request with requestData" \fixture -> do
          response <- send fixture "GET" "/parts/7?b=2&a=1" [ { name: HeaderName "cookie", value: HeaderValue "session=s%201" } ] ""
          HTTP.responseBody response `shouldEqual` "path (Just \"7\")\nquery [\"a\",\"b\"]\nhost true\ncookies (Just \"s 1\")"

        it "reads one part of the request at a time" \fixture -> do
          response <- send fixture "GET" "/cookie/7" [ { name: HeaderName "cookie", value: HeaderValue "a=1; session=s%201" } ] ""
          HTTP.responseBody response `shouldEqual` "(Just \"7\") (Just \"s 1\")"

      describe "protocol failures" do
        it "returns 404 for unknown paths" \fixture -> do
          response <- get fixture "/missing"
          status response `shouldEqual` 404
          HTTP.responseBody response `shouldEqual` "Not Found"

        it "returns 405 with Allow for known paths" \fixture -> do
          response <- post fixture "/repeat" "" []
          status response `shouldEqual` 405
          HTTP.responseHeader (HeaderName "allow") response `shouldEqual` Just (HeaderValue "GET")

        it "returns structured 400 responses for typed parse failures" \fixture -> do
          invalidPath <- get fixture "/numbers/not-an-int"
          invalidJson <- post fixture "/users" "{bad" [ contentType "application/json" ]
          missingBody <- post fixture "/plain" "" []
          status invalidPath `shouldEqual` 400
          status invalidJson `shouldEqual` 400
          status missingBody `shouldEqual` 400
          HTTP.responseBody invalidPath `shouldEqual` "{\"error\":\"Invalid request\",\"details\":[{\"field\":\"path\",\"error\":\"Invalid path parameter 'id': Expected an integer but got: not-an-int\"}]}"

        it "names each body field that didn't decode by its JSON path" \fixture -> do
          response <- post fixture "/tasks" "{\"title\":\"ship\",\"steps\":[{\"name\":\"a\"},{},{\"name\":3}]}" [ contentType "application/json" ]
          status response `shouldEqual` 400
          HTTP.responseBody response `shouldEqual` "{\"error\":\"Invalid request\",\"details\":[{\"field\":\"body.priority\",\"error\":\"expected Int, got undefined\"},{\"field\":\"body.steps[1].name\",\"error\":\"expected String, got undefined\"},{\"field\":\"body.steps[2].name\",\"error\":\"expected String, got number\"}]}"

        it "says why a body isn't JSON" \fixture -> do
          response <- post fixture "/users" "{bad" [ contentType "application/json" ]
          HTTP.responseBody response `shouldEqual` "{\"error\":\"Invalid request\",\"details\":[{\"field\":\"body\",\"error\":\"Invalid JSON at offset 1\"}]}"

        it "rejects unsupported request media types" \fixture -> do
          response <- post fixture "/users" "{\"name\":\"Ada\"}" [ contentType "text/plain" ]
          status response `shouldEqual` 415

        it "enforces the byte body limit" \fixture -> do
          let oversized = String.joinWith "" (Array.replicate 300 "💥")
          response <- post fixture "/plain" oversized [ contentType "text/plain" ]
          status response `shouldEqual` 413
          HTTP.responseBody response `shouldEqual` "Payload Too Large"

        it "converts handler exceptions to 500" \fixture -> do
          response <- get fixture "/crash"
          status response `shouldEqual` 500
          HTTP.responseBody response `shouldEqual` "Internal Server Error"
  )
