module RecoverySpec (spec) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Types (status302, status307)
import Test.Hspec
import TestServer
import Toy
import Warpy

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

-- | The note that the tests post.
note :: ByteString
note = BS.pack [1, 2, 255]

-- | A credential that gives each value of a list in turn, read at each
-- request, and the last again after the list.
inTurn :: [Either Text Text] -> IO Credential
inTurn values = do
  left <- newIORef values
  return $ EachRequest $ do
    v <- atomicModifyIORef' left (\vs -> case vs of [x] -> ([x], x); x : xs -> (xs, x); [] -> ([], Left "none"))
    return (Bearer <$> v)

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

