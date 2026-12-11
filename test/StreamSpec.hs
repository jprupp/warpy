-- | Streams of each form, 50 MB of them through a client whose bound on an
-- answer is 4 KiB: each is read whole, in the memory of a few items, and
-- 'callStrict' refuses it at the bound.
module StreamSpec (spec) where

import Control.Monad (when)
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Conduit (runConduit, (.|))
import Data.Conduit.List qualified as CL
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Stats (RTSStats (..), GCDetails (..), getRTSStats)
import System.Mem (performMajorGC)
import Test.Hspec
import TestServer
import Toy (ToyError, toyErrors)
import Warpy

-- | The size of each stream, and the bound on an answer.
total, bound :: Int
total = 50_000_000
bound = 4096

-- | A text of a thousand bytes, one item of a list or line.
wordJson :: Json Text
wordJson = jsonOf "Word" string E.text (A.withText "Word" return)

-- | The documentation of the hex in a field: the value whole, as a
-- client of 'call' would see it.
rawJson :: Json ByteString
rawJson =
  jsonOf "Raw" (object [field "result" string]) (const (E.pairs mempty)) (const (fail "documentation only"))

longList, jsonLinesOf :: Endpoint () (Stream Text)
longList = get "A long list" (segment "list") (jsonList wordJson)
jsonLinesOf = get "Long lines" (segment "lines") (jsonLines wordJson)

longBytes, longHex :: Endpoint () (Stream ByteString)
longBytes = get "Many bytes" (segment "bytes") (octets "application/octet-stream" string)
longHex = get "A long hex string in a field" (segment "hex") (jsonStream rawJson (InField "result" HexString))

-- | A page of one item, so many times.
pages :: Int -> a -> Stream a
pages n x = stream (replicate n (return [x]))

server :: [Handled ToyError]
server =
  [ Handled longList $ \() -> ok (pages (total `div` 1002) word),
    Handled jsonLinesOf $ \() -> ok (pages (total `div` 1003) word),
    Handled longBytes $ \() -> ok (pages (total `div` 1000) (BS.replicate 1000 120)),
    -- each byte is two digits of hex
    Handled longHex $ \() -> ok (pages (total `div` 2000) (BS.replicate 1000 171))
  ]
  where
    word = T.replicate 1000 "x"
    ok = return . Right

-- | Run the endpoints, and a client bounded at 4 KiB.
withBounded :: (Client ToyError -> IO a) -> IO a
withBounded act = withTcpServer (endpoints toyErrors server) $ \port -> do
  let url = "http://127.0.0.1:" <> T.pack (show port) <> "/"
  newClient toyErrors defaultTransportSettings {maxAnswer = Just bound} url >>= either (fail . T.unpack) act

-- | Read a stream with 'withCall': how many items and bytes came, and the
-- most memory live at a major collection every 5 MB, server included.
measured :: Client ToyError -> Endpoint () (Stream a) -> (a -> Int) -> IO (Either (Failure ToyError) (Int, Int, Int))
measured c e size = withCall c e () $ \next -> do
  peak <- newIORef 0
  let loop !n !b !mark =
        next >>= \case
          Nothing -> return (n, b)
          Just x -> do
            let b' = b + size x
            when (b' >= mark) $ do
              performMajorGC
              live <- fromIntegral . (.gc.gcdetails_live_bytes) <$> getRTSStats
              modifyIORef' peak (max live)
            loop (n + 1) b' (if b' >= mark then mark + 5_000_000 else mark)
  (n, b) <- loop (0 :: Int) 0 5_000_000
  (,,) n b <$> readIORef peak

spec :: Spec
spec = describe "a stream of 50 MB through a bound of 4 KiB" $ do
  -- a few items, the chunks of the network, and the rest of the process:
  -- a body held whole would be 50 MB
  let fits peak = peak < 4_000_000
  it "reads a JSON list item by item" $ withBounded $ \c -> do
    Right (n, b, peak) <- measured c longList T.length
    (n, b) `shouldBe` (total `div` 1002, 1000 * (total `div` 1002))
    peak `shouldSatisfy` fits
  it "reads JSON lines one at a time" $ withBounded $ \c -> do
    Right (n, b, peak) <- measured c jsonLinesOf T.length
    (n, b) `shouldBe` (total `div` 1003, 1000 * (total `div` 1003))
    peak `shouldSatisfy` fits
  it "reads bytes as they come" $ withBounded $ \c -> do
    Right (_, b, peak) <- measured c longBytes BS.length
    b `shouldBe` total
    peak `shouldSatisfy` fits
  it "reads hex in a field of JSON as bytes, as they come" $ withBounded $ \c -> do
    Right (_, b, peak) <- measured c longHex BS.length
    b `shouldBe` total `div` 2
    peak `shouldSatisfy` fits
  it "refuses each read whole at the bound" $ withBounded $ \c -> do
    let tooLarge = \case
          Left (AnswerTooLarge _) -> True
          _ -> False
    callStrict c longList () >>= (`shouldSatisfy` tooLarge)
    callStrict c longBytes () >>= (`shouldSatisfy` tooLarge)
  it "stops early, closing the connection, when the action ends" $ withBounded $ \c -> do
    seen <- newIORef (0 :: Int)
    r <- callEach c longList () (\_ -> modifyIORef' seen (+ 1) >> (< 10) <$> readIORef seen)
    r `shouldBe` Right ()
    readIORef seen `shouldReturn` 10
  it "gives the items as a Conduit source" $ withBounded $ \c ->
    withSource c jsonLinesOf () (\src -> runConduit (src .| CL.take 3))
      `shouldReturn` Right (replicate 3 (T.replicate 1000 "x"))
