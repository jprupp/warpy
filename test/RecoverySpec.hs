module RecoverySpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel, replicateConcurrently, waitCatch)
import Control.Concurrent.MVar (modifyMVar, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar)
import Control.Exception (finally)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Network.HTTP.Types
  ( methodGet,
    methodPost,
    status200,
    status302,
    status307,
    status401,
    status408,
    status413,
    status429,
    status502,
    status503,
    status504,
  )
import Network.Socket.ByteString qualified as SB
import Network.WebSockets qualified as WS
import Numeric.Natural (Natural)
import System.Timeout (timeout)
import Test.Hspec
import TestServer
import Toy
import Warpy
import Warpy.Rpc

-- | A policy that records its waits and its steps instead of sleeping, at
-- a fixed time, and what it recorded.
data Recorded = Recorded
  { policy :: Recovery,
    waits :: IO [Int],
    steps :: IO [Step]
  }

-- | Monday 7 December 2026, at noon, the time of 'recorded'.
noon :: UTCTime
noon = UTCTime (fromGregorian 2026 12 7) (12 * 3600)

recorded :: IO Recorded
recorded = do
  ws <- newIORef []
  ss <- newIORef []
  return
    Recorded
      { policy =
          defaultRecovery
            { sleep = \us -> modifyIORef' ws (us :),
              clock = return noon,
              onStep = \s -> modifyIORef' ss (s :)
            },
        waits = reverse <$> readIORef ws,
        steps = reverse <$> readIORef ss
      }

-- | The numbers of requests of the steps that gave up.
gaveUp :: [Step] -> [Int]
gaveUp ss = [n | GivingUp n _ <- ss]

-- | A client of a server at a base URL.
clientAt :: TransportSettings -> Text -> IO (Client ToyError)
clientAt s url = newClient toyErrors s url >>= either (fail . T.unpack) return

-- | The base URL of a port of the loopback.
local :: Int -> Text
local port = "http://127.0.0.1:" <> T.pack (show port) <> "/"

-- | Run a server that answers as a script says, and an action with a
-- client of it: what the action gave, and the requests that the server got.
scripted :: [Scripted] -> (Client ToyError -> IO a) -> IO (a, [Req])
scripted = scriptedWith defaultTransportSettings

scriptedWith :: TransportSettings -> [Scripted] -> (Client ToyError -> IO a) -> IO (a, [Req])
scriptedWith s answers act = do
  script <- newScript answers
  withScriptServer script $ \port -> do
    r <- clientAt s (local port) >>= act
    (r,) <$> script.received

-- | An answer of a status with headers and no body.
bare :: Int -> [(ByteString, ByteString)] -> Scripted
bare code hs = Reply (Resp code "Status" hs [])

-- | "Not now", with @Retry-After@.
later :: Int -> ByteString -> Scripted
later code wait = bare code [("Retry-After", wait)]

-- | A redirect.
moved :: Int -> ByteString -> Scripted
moved code location = bare code [("Location", location)]

-- | The answers of 'height' and of 'postNote'.
heightOk, noteOk :: Scripted
heightOk = Reply (respond 200 "text/plain; charset=utf-8" "100")
noteOk = Reply (respond 200 "application/json" "{\"id\":\"0102ff\",\"new\":false}")

-- | The answer of 'height' on a connection made after the first: another
-- height, so that a test tells the two answers apart.
heightNext :: Scripted
heightNext = Reply (respond 200 "text/plain; charset=utf-8" "101")

-- | The note that the tests post.
note :: ByteString
note = BS.pack [1, 2, 255]

-- | The method, path and body of a request.
seen :: Req -> (ByteString, ByteString, ByteString)
seen q = (q.method, q.target, q.body)

isUnanswered :: Either (Failure e) a -> Bool
isUnanswered = \case Left (Unanswered _) -> True; _ -> False

-- | A credential that gives each value of a list in turn, read at each
-- request, and the last again after the list.
inTurn :: [Either Text Text] -> IO Credential
inTurn values = do
  left <- newIORef values
  return $ EachRequest $ do
    v <- atomicModifyIORef' left (\vs -> case vs of [x] -> ([x], x); x : xs -> (xs, x); [] -> ([], Left "none"))
    return (Bearer <$> v)

-- | @GET \/keyed@, with a key in a header of its own: the height, as text.
keyed :: Endpoint Text Natural
keyed = get "The height, for a key" (segment "keyed" *> header "X-Api-Key" textCodec id) (text natural)

-- | @echo@ of JSON-RPC.
echo :: Method Text Text
echo = method "echo" "The same text" (param "text" textJson id) textJson
  where
    textJson = jsonOf "Text" string E.text A.parseJSON

spec :: Spec
spec = do
  describe "call" $ do
    -- each answer that the wrapper acts on, and a second answer that it
    -- would take: call takes neither
    let cases =
          [ ("a 429 with Retry-After", [later 429 "1", heightOk]),
            ("a 503 with Retry-After", [later 503 "1", heightOk]),
            ("a 503 without Retry-After", [bare 503 [], heightOk]),
            ("a 408", [bare 408 [], heightOk]),
            ("a 413 with Retry-After", [later 413 "1", heightOk]),
            ("a 502", [bare 502 [], heightOk]),
            ("a 504", [bare 504 [], heightOk]),
            ("a 401", [bare 401 [], heightOk]),
            ("a 301", [moved 301 "/moved", heightOk]),
            ("a 302", [moved 302 "/moved", heightOk]),
            ("a 303", [moved 303 "/moved", heightOk]),
            ("a 307", [moved 307 "/moved", heightOk]),
            ("a 308", [moved 308 "/moved", heightOk]),
            ("no answer", [HangUp, heightOk])
          ]
    forM_ cases $ \(name, answers) ->
      it ("sends one request after " <> name) $ do
        settings <- (\cr -> defaultTransportSettings {credential = Just cr}) <$> inTurn [Right "a", Right "b"]
        (r, reqs) <- scriptedWith settings answers (\c -> call c height ())
        r `shouldNotBe` Right 100
        length reqs `shouldBe` 1
    it "gives a redirect as a failure with where it points" $ do
      (r, reqs) <- scripted [moved 302 "/moved", heightOk] (\c -> call c height ())
      r `shouldBe` Left (Redirected status302 "/moved")
      length reqs `shouldBe` 1
    it "sends a POST once after a 307" $ do
      (r, reqs) <- scripted [moved 307 "/moved", noteOk] (\c -> call c postNote note)
      r `shouldBe` Left (Redirected status307 "/moved")
      length reqs `shouldBe` 1

  describe "not now" $ do
    it "waits the seconds of Retry-After after a 429, and sends again" $ do
      rec <- recorded
      (r, reqs) <- scripted [later 429 "3", heightOk] (\c -> callWith rec.policy c height ())
      r `shouldBe` Right 100
      length reqs `shouldBe` 2
      rec.waits `shouldReturn` [3000000]
      rec.steps `shouldReturn` [Waiting status429 3000000]
    it "waits until the date of Retry-After, in each of its three forms, a date past being none" $ do
      rec <- recorded
      let answers =
            [ later 429 "Mon, 07 Dec 2026 12:00:05 GMT",
              later 429 "Mon, 07 Dec 2026 11:00:00 GMT",
              later 429 "Monday, 07-Dec-26 12:00:07 GMT",
              later 429 "Mon Dec  7 12:00:09 2026",
              heightOk
            ]
      (r, reqs) <- scripted answers (\c -> callWith rec.policy c height ())
      r `shouldBe` Right 100
      length reqs `shouldBe` 5
      rec.waits `shouldReturn` [5000000, 0, 7000000, 9000000]
    it "reads a year of two digits as no more than 50 years ahead" $ do
      rec <- recorded
      -- 2069 is 43 years ahead, past the bound of a minute; 1994 is past
      (r, reqs) <-
        scripted
          [later 429 "Sunday, 06-Nov-94 08:49:37 GMT", later 429 "Friday, 01-Jan-69 00:00:00 GMT", heightOk]
          (\c -> callWith rec.policy c height ())
      r `shouldBe` Left (Unexpected status429 "")
      length reqs `shouldBe` 2
      rec.waits `shouldReturn` [0]
    it "waits the policy's backoff after a 429 without Retry-After" $ do
      rec <- recorded
      let p = (rec.policy) {backoff = (* 1000)}
      (r, _) <- scripted [bare 429 [], bare 429 [], heightOk] (\c -> callWith p c height ())
      r `shouldBe` Right 100
      rec.waits `shouldReturn` [1000, 2000]
    it "doubles a wait of a second by default" $ do
      rec <- recorded
      (r, _) <- scripted [bare 429 [], bare 429 [], bare 429 [], heightOk] (\c -> callWith rec.policy c height ())
      r `shouldBe` Right 100
      rec.waits `shouldReturn` [1000000, 2000000, 4000000]
    it "does not wait a wait longer than the bound leaves, and gives the 429 at once" $ do
      rec <- recorded
      let p = (rec.policy) {maxWaiting = 10000000}
      (r, reqs) <- scripted [later 429 "6", later 429 "6", heightOk] (\c -> callWith p c height ())
      r `shouldBe` Left (Unexpected status429 "")
      length reqs `shouldBe` 2
      rec.waits `shouldReturn` [6000000]
      gaveUp <$> rec.steps `shouldReturn` [2]
    it "sends no more requests than its bound" $ do
      rec <- recorded
      let p = (rec.policy) {maxRequests = 3}
      (r, reqs) <- scripted (replicate 5 (later 429 "0") <> [heightOk]) (\c -> callWith p c height ())
      r `shouldBe` Left (Unexpected status429 "")
      length reqs `shouldBe` 3
      gaveUp <$> rec.steps `shouldReturn` [3]
    it "sends a POST again after a 503 with Retry-After, the same request" $ do
      rec <- recorded
      (r, reqs) <- scripted [later 503 "2", noteOk] (\c -> callWith rec.policy c postNote note)
      r `shouldBe` Right (False, "0102ff")
      map seen reqs `shouldBe` replicate 2 ("POST", "/notes", "0102ff")
      rec.waits `shouldReturn` [2000000]
    it "sends a GET again after a 503 without Retry-After, after the backoff" $ do
      rec <- recorded
      (r, _) <- scripted [bare 503 [], heightOk] (\c -> callWith rec.policy c height ())
      r `shouldBe` Right 100
      rec.waits `shouldReturn` [1000000]
    it "sends a POST again after a 503 without Retry-After only when it is stated repeatable" $ do
      rec <- recorded
      (r, reqs) <- scripted [bare 503 [], noteOk] (\c -> callWith rec.policy c postNote note)
      r `shouldBe` Left (Unexpected status503 "")
      length reqs `shouldBe` 1
      gaveUp <$> rec.steps `shouldReturn` [1]
      (r', reqs') <- scripted [bare 503 [], noteOk] (\c -> callWith (rec.policy) {repeatable = True} c postNote note)
      r' `shouldBe` Right (False, "0102ff")
      length reqs' `shouldBe` 2
    it "takes a 503 that the endpoint lists as its answer" $ do
      rec <- recorded
      let unwellJson = "{\"ok\":false,\"height\":100,\"problems\":[\"unwell\"]}"
          unwell = Resp 503 "Unavailable" [("Content-Type", "application/json"), ("Retry-After", "5")] [unwellJson]
      (r, reqs) <- scripted [Reply unwell, heightOk] (\c -> callWith rec.policy c health ())
      r `shouldBe` Right (Health False (Just 100) ["unwell"])
      length reqs `shouldBe` 1
    it "sends a POST again after a 408, and after a 413 with Retry-After" $ do
      rec <- recorded
      (r, reqs) <- scripted [bare 408 [], later 413 "4", noteOk] (\c -> callWith rec.policy c postNote note)
      r `shouldBe` Right (False, "0102ff")
      length reqs `shouldBe` 3
      rec.steps `shouldReturn` [Waiting status408 1000000, Waiting status413 4000000]
    it "takes a 413 without Retry-After as the answer" $ do
      rec <- recorded
      (r, reqs) <- scripted [bare 413 [], noteOk] (\c -> callWith rec.policy c postNote note)
      r `shouldSatisfy` either (const True) (const False)
      length reqs `shouldBe` 1
      rec.steps `shouldReturn` []
    it "sends a GET again after a 502 or a 504, and a POST only when it is stated repeatable" $ do
      rec <- recorded
      (r, _) <- scripted [bare 502 [], bare 504 [], heightOk] (\c -> callWith rec.policy c height ())
      r `shouldBe` Right 100
      rec.steps `shouldReturn` [Waiting status502 1000000, Waiting status504 2000000]
      (r', reqs') <- scripted [bare 502 [], noteOk] (\c -> callWith rec.policy c postNote note)
      r' `shouldBe` Left (Unexpected status502 "")
      length reqs' `shouldBe` 1
      (r'', reqs'') <- scripted [bare 504 [], noteOk] (\c -> callWith (rec.policy) {repeatable = True} c postNote note)
      r'' `shouldBe` Right (False, "0102ff")
      length reqs'' `shouldBe` 2
    it "ends the call at once when the thread is cancelled during a wait" $ do
      entered <- newEmptyMVar
      let p = defaultRecovery {sleep = \us -> putMVar entered () >> threadDelay us, maxWaiting = maxBound}
      script <- newScript [later 429 "3600", heightOk]
      withScriptServer script $ \port -> do
        c <- clientAt defaultTransportSettings (local port)
        waiting <- async (callWith p c height ())
        -- the call waits, or the test fails rather than waits for ever
        timeout 10000000 (takeMVar entered) `shouldReturn` Just ()
        timeout 10000000 (cancel waiting) `shouldReturn` Just ()
        r <- waitCatch waiting
        either (const True) (const False) r `shouldBe` True
        length <$> script.received `shouldReturn` 1

  describe "redirects" $ do
    let follows code m = it ("follows a " <> show code <> " of a " <> C.unpack m) $ do
          rec <- recorded
          (r, reqs) <-
            if m == methodGet
              then scripted [moved code "/moved", heightOk] (\c -> fmap (const ()) <$> callWith rec.policy c height ())
              else scripted [moved code "/moved", noteOk] $ \c ->
                fmap (const ()) <$> callWith rec.policy c postNote note
          r `shouldBe` Right ()
          map (.target) reqs `shouldBe` [if m == methodGet then "/compat/q/getblockcount" else "/notes", "/moved"]
    forM_ [301, 302, 307, 308] $ \code -> follows code methodGet
    forM_ [307, 308] $ \code ->
      it ("sends the same POST, body included, after a " <> show code) $ do
        rec <- recorded
        (r, reqs) <- scripted [moved code "/moved", noteOk] (\c -> callWith rec.policy c postNote note)
        r `shouldBe` Right (False, "0102ff")
        map seen reqs `shouldBe` [("POST", "/notes", "0102ff"), ("POST", "/moved", "0102ff")]
        steps <- rec.steps
        [(fromEnum st, m) | Following st m _ <- steps] `shouldBe` [(code, methodPost)]
    forM_ [301, 302] $ \code ->
      it ("does not follow a " <> show code <> " of a POST, and gives where it points") $ do
        rec <- recorded
        (r, reqs) <- scripted [moved code "/moved", noteOk] (\c -> callWith rec.policy c postNote note)
        r `shouldSatisfy` \case Left (Redirected st "/moved") -> fromEnum st == code; _ -> False
        length reqs `shouldBe` 1
        gaveUp <$> rec.steps `shouldReturn` [1]
    it "follows a 303 of a GET with a GET" $ do
      rec <- recorded
      (r, reqs) <- scripted [moved 303 "/moved", heightOk] (\c -> callWith rec.policy c height ())
      r `shouldBe` Right 100
      map seen reqs `shouldBe` [("GET", "/compat/q/getblockcount", ""), ("GET", "/moved", "")]
    it "follows a 303 of a POST with a GET without a body, and reads its answer as the endpoint's" $ do
      rec <- recorded
      (r, reqs) <- scripted [moved 303 "/result/1", noteOk] (\c -> callWith rec.policy c postNote note)
      r `shouldBe` Right (False, "0102ff")
      map seen reqs `shouldBe` [("POST", "/notes", "0102ff"), ("GET", "/result/1", "")]
      map (lookup "Content-Type" . (.headers)) reqs `shouldBe` [Just "text/plain", Nothing]
      steps <- rec.steps
      [m | Following _ m _ <- steps] `shouldBe` [methodGet]
    it "resolves a relative Location against the URL of the request" $ do
      rec <- recorded
      (r, reqs) <-
        scripted [moved 302 "elsewhere?x=1", moved 302 "../up", heightOk] (\c -> callWith rec.policy c height ())
      r `shouldBe` Right 100
      map (.target) reqs `shouldBe` ["/compat/q/getblockcount", "/compat/q/elsewhere?x=1", "/compat/up"]
    it "follows a chain" $ do
      rec <- recorded
      (r, reqs) <-
        scripted [moved 301 "/a", moved 302 "/b", moved 307 "/c", heightOk] (\c -> callWith rec.policy c height ())
      r `shouldBe` Right 100
      map (.target) reqs `shouldBe` ["/compat/q/getblockcount", "/a", "/b", "/c"]
    it "stops at a loop, with the redirect that closes it" $ do
      rec <- recorded
      (r, reqs) <-
        scripted [moved 302 "/y", moved 302 "/compat/q/getblockcount", heightOk] $ \c ->
          callWith rec.policy c height ()
      r `shouldBe` Left (Redirected status302 "/compat/q/getblockcount")
      length reqs `shouldBe` 2
      gaveUp <$> rec.steps `shouldReturn` [2]
    it "stops after its bound of redirects" $ do
      rec <- recorded
      let p = (rec.policy) {maxRedirects = 2}
      (r, reqs) <- scripted [moved 302 "/a", moved 302 "/b", moved 302 "/c", heightOk] (\c -> callWith p c height ())
      r `shouldBe` Left (Redirected status302 "/c")
      length reqs `shouldBe` 3
      gaveUp <$> rec.steps `shouldReturn` [3]
    it "waits the Retry-After of a redirect before it follows" $ do
      rec <- recorded
      let waitThenMove = bare 307 [("Location", "/moved"), ("Retry-After", "2")]
      (r, _) <- scripted [waitThenMove, heightOk] (\c -> callWith rec.policy c height ())
      r `shouldBe` Right 100
      rec.waits `shouldReturn` [2000000]
    it "sends the credential to its own origin only" $ do
      rec <- recorded
      other <- newScript []
      withScriptServer other $ \otherPort -> do
        own <- newScript []
        withScriptServer own $ \ownPort -> do
          -- localhost and 127.0.0.1 are two origins, as two ports are
          own.append [moved 307 ("http://localhost:" <> C.pack (show otherPort) <> "/there"), heightOk]
          other.append [moved 307 ("http://127.0.0.1:" <> C.pack (show ownPort) <> "/back")]
          c <- clientAt defaultTransportSettings {credential = Just (Bearer "s3cret")} (local ownPort)
          callWith rec.policy c height () `shouldReturn` Right 100
          map (lookup "Authorization" . (.headers)) <$> own.received `shouldReturn` replicate 2 (Just "Bearer s3cret")
          map (lookup "Authorization" . (.headers)) <$> other.received `shouldReturn` [Nothing]
    it "sends no header of the endpoint to another origin, but the type of the body, and all to its own" $ do
      rec <- recorded
      other <- newScript []
      withScriptServer other $ \otherPort -> do
        own <- newScript []
        withScriptServer own $ \ownPort -> do
          let there = "http://localhost:" <> C.pack (show otherPort)
          own.append [moved 307 (there <> "/there"), heightOk, moved 307 (there <> "/note"), noteOk]
          other.append [moved 307 ("http://127.0.0.1:" <> C.pack (show ownPort) <> "/back"), noteOk]
          c <- clientAt defaultTransportSettings (local ownPort)
          callWith rec.policy c keyed "k3y" `shouldReturn` Right 100
          callWith rec.policy c postNote note `shouldReturn` Right (False, "0102ff")
          map (lookup "X-Api-Key" . (.headers)) <$> own.received `shouldReturn` [Just "k3y", Just "k3y", Nothing]
          others <- other.received
          map (lookup "X-Api-Key" . (.headers)) others `shouldBe` [Nothing, Nothing]
          -- the body of a 307 goes along, with its type
          [(seen q, lookup "Content-Type" q.headers) | q <- drop 1 others]
            `shouldBe` [(("POST", "/note", "0102ff"), Just "text/plain")]
    it "does not follow a redirect to https on a transport made for http" $ do
      rec <- recorded
      (r, reqs) <- scripted [moved 301 "https://127.0.0.1:1/", heightOk] (\c -> callWith rec.policy c height ())
      r `shouldBe` Left (Redirected (toEnum 301) "https://127.0.0.1:1/")
      length reqs `shouldBe` 1
      gaveUp <$> rec.steps `shouldReturn` [1]
    it "does not follow a Location with a user and a password, nor one that is no URL of HTTP" $ do
      rec <- recorded
      (r, _) <- scripted [moved 302 "http://user:pass@127.0.0.1:1/", heightOk] (\c -> callWith rec.policy c height ())
      r `shouldBe` Left (Redirected status302 "http://user:pass@127.0.0.1:1/")
      (r', _) <- scripted [moved 302 "ftp://127.0.0.1/x", heightOk] (\c -> callWith rec.policy c height ())
      r' `shouldBe` Left (Redirected status302 "ftp://127.0.0.1/x")
      gaveUp <$> rec.steps `shouldReturn` [1, 1]
    it "follows over TLS, and never from https to http" $ do
      rec <- recorded
      plain <- newScript [heightOk]
      withScriptServer plain $ \plainPort -> do
        let toPlain = moved 302 ("http://127.0.0.1:" <> C.pack (show plainPort) <> "/")
        tls <- newScript [moved 307 "/moved", toPlain, heightOk]
        withTlsServer tls $ \port -> do
          let settings = defaultTransportSettings {authorities = Just "test/data/test-ca.pem"}
          c <- clientAt settings ("https://localhost:" <> T.pack (show port) <> "/")
          r <- callWith rec.policy c height ()
          r `shouldSatisfy` \case Left (Redirected st _) -> st == status302; _ -> False
          map (.target) <$> tls.received `shouldReturn` ["/compat/q/getblockcount", "/moved"]
          length <$> plain.received `shouldReturn` 0
    it "follows on a Unix socket only to its own server" $ do
      rec <- recorded
      script <- newScript [moved 302 "/moved", heightOk, moved 302 "http://elsewhere/x", heightOk]
      withUnixServer (\q -> maybe (respond 599 "" "") id <$> script.serve q) $ \file -> do
        Right t <- unixTransport defaultTransportSettings file "http://localhost/"
        callWith rec.policy (Client t toyErrors) height () `shouldReturn` Right 100
        callWith rec.policy (Client t toyErrors) height ()
          `shouldReturn` Left (Redirected status302 "http://elsewhere/x")
        map (.target) <$> script.received
          `shouldReturn` ["/compat/q/getblockcount", "/moved", "/compat/q/getblockcount"]

  describe "the connection" $ do
    it "sends again when nothing was sent: the server was not there yet" $ do
      rec <- recorded
      script <- newScript [heightOk]
      withLateServer script $ \port start -> do
        c <- clientAt defaultTransportSettings (local port)
        listening <- newIORef False
        -- the server comes up during the first wait
        let up = readIORef listening >>= (`unless` (start >> writeIORef listening True))
            p = (rec.policy) {sleep = \us -> rec.policy.sleep us >> up}
        callWith p c height () `shouldReturn` Right 100
        length <$> script.received `shouldReturn` 1
        rec.waits `shouldReturn` [1000000]
    it "sends again when the credential could not be read: nothing was sent" $ do
      rec <- recorded
      cr <- inTurn [Left "the node is starting", Right "t"]
      (r, reqs) <-
        scriptedWith defaultTransportSettings {credential = Just cr} [heightOk] (\c -> callWith rec.policy c height ())
      r `shouldBe` Right 100
      map (lookup "Authorization" . (.headers)) reqs `shouldBe` [Just "Bearer t"]
    it "sends a GET again when no answer came" $ do
      rec <- recorded
      (r, reqs) <- scripted [HangUp, heightOk] (\c -> callWith rec.policy c height ())
      r `shouldBe` Right 100
      length reqs `shouldBe` 2
    it "does not send a POST again when no answer came, unless it is stated repeatable" $ do
      rec <- recorded
      (r, reqs) <- scripted [HangUp, noteOk] (\c -> callWith rec.policy c postNote note)
      r `shouldSatisfy` isUnanswered
      length reqs `shouldBe` 1
      gaveUp <$> rec.steps `shouldReturn` [1]
      (r', reqs') <- scripted [HangUp, noteOk] (\c -> callWith (rec.policy) {repeatable = True} c postNote note)
      r' `shouldBe` Right (False, "0102ff")
      length reqs' `shouldBe` 2

  -- The server answers a call and keeps the connection, and so does the
  -- client. Then the server closes it, as it does to a connection idle for
  -- too long, and the client writes its next request on it.
  describe "a kept connection that the server closed" $ do
    it "fails a POST as unanswered, and the server gets no second request" $ do
      script <- newScript [noteOk, noteOk]
      withKeepingServer script.serve $ \port closeIdle -> do
        c <- clientAt defaultTransportSettings (local port)
        call c postNote note `shouldReturn` Right (False, "0102ff")
        closeIdle
        call c postNote note >>= (`shouldSatisfy` isUnanswered)
        length <$> script.received `shouldReturn` 1
    it "gives a GET its answer, sent again on a new connection" $ do
      script <- newScript [heightOk, heightNext]
      withKeepingServer script.serve $ \port closeIdle -> do
        c <- clientAt defaultTransportSettings (local port)
        call c height () `shouldReturn` Right 100
        closeIdle
        call c height () `shouldReturn` Right 101
        length <$> script.received `shouldReturn` 2
    it "gives a GET its answer when three kept connections were all closed" $ do
      script <- newScript [heightOk, heightOk, heightOk, heightNext]
      arrived <- newMVar (0 :: Int)
      together <- newEmptyMVar
      -- the first three requests are answered once all three have come, so
      -- that each has a connection of its own
      let gathered req = do
            n <- modifyMVar arrived (\k -> return (k + 1, k + 1))
            when (n == 3) (putMVar together ())
            when (n <= 3) (readMVar together)
            script.serve req
      withKeepingServer gathered $ \port closeIdle -> do
        c <- clientAt defaultTransportSettings (local port)
        replicateConcurrently 3 (call c height ()) `shouldReturn` [Right 100, Right 100, Right 100]
        closeIdle
        call c height () `shouldReturn` Right 101
        length <$> script.received `shouldReturn` 4
    it "gives a GET its answer over TLS" $ do
      script <- newScript [heightOk, heightNext]
      withKeepingTlsServer script.serve $ \port closeIdle -> do
        let settings = defaultTransportSettings {authorities = Just "test/data/test-ca.pem"}
        c <- clientAt settings ("https://localhost:" <> T.pack (show port) <> "/")
        call c height () `shouldReturn` Right 100
        closeIdle
        call c height () `shouldReturn` Right 101
        length <$> script.received `shouldReturn` 2
    it "gives callWith the answer of a GET with no wait and no step" $ do
      rec <- recorded
      script <- newScript [heightOk, heightNext]
      withKeepingServer script.serve $ \port closeIdle -> do
        c <- clientAt defaultTransportSettings (local port)
        callWith rec.policy c height () `shouldReturn` Right 100
        closeIdle
        callWith rec.policy c height () `shouldReturn` Right 101
        rec.waits `shouldReturn` []
        rec.steps `shouldReturn` []
    it "does not send a GET again when the bound on the call passes: the server got it" $ do
      script <- newScript [heightOk, heightNext, heightNext]
      answering <- newEmptyMVar
      -- the second request is read, and answered only when the test ends
      let slow req = do
            r <- script.serve req
            n <- length <$> script.received
            when (n == 2) (readMVar answering)
            return r
      withKeepingServer slow $ \port _ -> do
        Client t errs <- clientAt defaultTransportSettings (local port)
        call (Client t errs) height () `shouldReturn` Right 100
        r <- call (Client (withTimeout (Just 200000) t) errs) height () `finally` putMVar answering ()
        r `shouldSatisfy` isUnanswered
        length <$> script.received `shouldReturn` 2
    it "fails a GET as unreachable when the server is gone: no new connection is made" $ do
      script <- newScript [heightOk]
      c <- withKeepingServer script.serve $ \port closeIdle -> do
        c <- clientAt defaultTransportSettings (local port)
        call c height () `shouldReturn` Right 100
        closeIdle
        return c
      call c height () >>= (`shouldSatisfy` \case Left (Unreachable _) -> True; _ -> False)
    -- the methods of RFC 9110, section 9.2.2, through 'exchange', which
    -- takes any method
    forM_ ["HEAD", "PUT", "DELETE", "OPTIONS", "TRACE"] $ \m ->
      it ("gives " <> C.unpack m <> " its answer, sent again on a new connection") $ do
        script <- newScript [bare 200 [], bare 200 []]
        withKeepingServer script.serve $ \port closeIdle -> do
          Right t <- newTransport defaultTransportSettings (local port)
          exchange t m "application/json" "{}" `shouldReturn` Answered status200 Nothing ""
          closeIdle
          exchange t m "application/json" "{}" `shouldReturn` Answered status200 Nothing ""
          map (.method) <$> script.received `shouldReturn` [m, m]
    it "fails a PATCH with no answer, and the server gets no second request" $ do
      script <- newScript [bare 200 [], bare 200 []]
      withKeepingServer script.serve $ \port closeIdle -> do
        Right t <- newTransport defaultTransportSettings (local port)
        exchange t "PATCH" "application/json" "{}" `shouldReturn` Answered status200 Nothing ""
        closeIdle
        exchange t "PATCH" "application/json" "{}" >>= (`shouldSatisfy` \case NoAnswer _ -> True; _ -> False)
        length <$> script.received `shouldReturn` 1

  describe "a credential read at each request" $ do
    it "is read again once after a 401, and the request sent again at once" $ do
      rec <- recorded
      cr <- inTurn [Right "old", Right "new"]
      (r, reqs) <-
        scriptedWith defaultTransportSettings {credential = Just cr} [bare 401 [], heightOk] $ \c ->
          callWith rec.policy c height ()
      r `shouldBe` Right 100
      map (lookup "Authorization" . (.headers)) reqs `shouldBe` [Just "Bearer old", Just "Bearer new"]
      rec.steps `shouldReturn` [RereadingCredential]
      rec.waits `shouldReturn` []
    it "is read again once a call only" $ do
      rec <- recorded
      cr <- inTurn [Right "old", Right "new"]
      (r, reqs) <-
        scriptedWith defaultTransportSettings {credential = Just cr} [bare 401 [], bare 401 [], heightOk] $ \c ->
          callWith rec.policy c height ()
      r `shouldBe` Left (Unexpected status401 "")
      length reqs `shouldBe` 2
      gaveUp <$> rec.steps `shouldReturn` [2]
    it "is not asked again when it is fixed" $ do
      rec <- recorded
      (r, reqs) <-
        scriptedWith defaultTransportSettings {credential = Just (Bearer "t")} [bare 401 [], heightOk] $ \c ->
          callWith rec.policy c height ()
      r `shouldBe` Left (Unexpected status401 "")
      length reqs `shouldBe` 1
      rec.steps `shouldReturn` []

  describe "a list read one item at a time" $ do
    let items2 =
          Resp 200 "OK" [("Content-Type", "application/json")] ["[{\"n\":1,\"square\":1},{\"n\":2,\"square\":4}]"]
    it "is asked again after a 503 before its first item" $ do
      rec <- recorded
      items <- newIORef []
      (r, reqs) <- scripted [later 503 "1", Reply items2] $ \c ->
        callEachWith rec.policy c numbers 2 (\x -> modifyIORef' items (x :) >> return True)
      r `shouldBe` Right ()
      reverse <$> readIORef items `shouldReturn` [Number 1 1, Number 2 4]
      length reqs `shouldBe` 2
    it "is not asked again once an item was handed over" $ do
      rec <- recorded
      connections <- newIORef (0 :: Int)
      let cutShort conn = do
            modifyIORef' connections (+ 1)
            void (SB.recv conn 4096)
            SB.sendAll conn "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 1000\r\n\r\n"
            SB.sendAll conn "[{\"n\":1,\"square\":1},"
      withRawServer cutShort $ \port -> do
        c <- clientAt defaultTransportSettings (local port)
        items <- newIORef (0 :: Int)
        r <- callEachWith rec.policy c numbers 2 (\_ -> modifyIORef' items (+ 1) >> return True)
        r `shouldSatisfy` isUnanswered
        readIORef items `shouldReturn` 1
        readIORef connections `shouldReturn` 1

    it "is asked again on a new connection when the server closed the kept one" $ do
      script <- newScript [Reply items2, Reply items2]
      withKeepingServer script.serve $ \port closeIdle -> do
        c <- clientAt defaultTransportSettings (local port)
        items <- newIORef []
        let listed = callEach c numbers 2 (\x -> modifyIORef' items (x :) >> return True)
        listed `shouldReturn` Right ()
        closeIdle
        listed `shouldReturn` Right ()
        reverse <$> readIORef items `shouldReturn` [Number 1 1, Number 2 4, Number 1 1, Number 2 4]
        length <$> script.received `shouldReturn` 2

  describe "a WebSocket" $ do
    it "is opened again after a 503 to its handshake, after the wait asked" $ do
      rec <- recorded
      connections <- newIORef (0 :: Int)
      let server conn = do
            n <- atomicModifyIORef' connections (\k -> (k + 1, k + 1))
            if n == 1
              then do
                void (SB.recv conn 4096)
                SB.sendAll conn "HTTP/1.1 503 Busy\r\nRetry-After: 2\r\nContent-Length: 0\r\n\r\n"
              else do
                waiting <- WS.makePendingConnection conn WS.defaultConnectionOptions
                ch <- channelOf eventJson subscribeJson <$> WS.acceptRequest waiting
                ch.send (Event "t" 1)
                ch.close 1000 "done"
      withRawServer server $ \port -> do
        c <- clientAt defaultTransportSettings (local port)
        connectWith rec.policy c events () (\ch -> ch.receive) `shouldReturn` Right (Message (Event "t" 1))
        rec.waits `shouldReturn` [2000000]
        readIORef connections `shouldReturn` 2

  describe "JSON-RPC" $ do
    let busy = Reply (respond 503 "text/html" "Work queue depth exceeded")
        hi = Reply (respond 200 "application/json" "{\"result\":\"hi\",\"error\":null,\"id\":0}")
    it "sends a call again after a 503 without Retry-After only when it is stated repeatable" $ do
      rec <- recorded
      script <- newScript [busy, hi, busy, hi]
      withScriptServer script $ \port -> do
        Right t <- newTransport defaultTransportSettings (local port)
        rpcWith rec.policy (RpcClient t JsonRpc10) echo "hi"
          `shouldReturn` Left (RpcRefused status503 "Work queue depth exceeded")
        length <$> script.received `shouldReturn` 1
        _ <- rpc (RpcClient t JsonRpc10) echo "hi"
        rpcWith (rec.policy) {repeatable = True} (RpcClient t JsonRpc10) echo "hi" `shouldReturn` Right "hi"
        length <$> script.received `shouldReturn` 4
    it "sends a call once when the server closed its kept connection: it has no answer" $ do
      script <- newScript [hi, hi]
      withKeepingServer script.serve $ \port closeIdle -> do
        Right t <- newTransport defaultTransportSettings (local port)
        rpc (RpcClient t JsonRpc10) echo "hi" `shouldReturn` Right "hi"
        closeIdle
        rpc (RpcClient t JsonRpc10) echo "hi" >>= (`shouldSatisfy` \case Left (RpcNoAnswer _) -> True; _ -> False)
        length <$> script.received `shouldReturn` 1
