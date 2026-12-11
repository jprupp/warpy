-- No full laziness: with optimisation, GHC would float the toy server's
-- long lists out to constants of the module, which stay live once read
-- and count against the bound of the tests after them.
{-# OPTIONS_GHC -fno-full-laziness #-}

-- | Streams of each form, 50 MB of them through a client whose bound on an
-- answer is 4 KiB: each is read whole, in the memory of a few items, and
-- 'callStrict' refuses it at the bound. The same of the result of a call of
-- JSON-RPC.
module StreamSpec (spec) where

import Control.Monad (when)
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C
import Data.Conduit (runConduit, (.|))
import Data.Conduit.List qualified as CL
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import System.Mem (performMajorGC)
import Test.Hspec
import TestServer
import Toy (ToyError, toyErrors)
import Warpy
import Warpy.Rpc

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

longBytes, longHex, longHexText :: Endpoint () (Stream ByteString)
longBytes = get "Many bytes" (segment "bytes") (octets "application/octet-stream" string)
longHexText = get "Bytes in hexadecimal text" (segment "hextext") (hexText "text/plain" string)
longHex = get "A long hex string in a field" (segment "hex") (jsonStream rawJson (InField "result" HexString))

-- | One of two streams, a list of words or bytes in hexadecimal text, as
-- the path chooses.
chosen :: Text -> Endpoint () (Either (Stream Text) (Stream ByteString))
chosen p = get "Words or bytes" (segment p) (choice (jsonList wordJson) (hexText "text/plain" string))

-- | The documentation of a list of objects, each a height and its words.
nestedJson :: Json Int
nestedJson =
  jsonOf "Nested" (object [field "blocks" (array integer)]) (const (E.pairs mempty)) (const (fail "documentation only"))

-- | The head of an object of words: its height.
heightJson :: Json Int
heightJson =
  jsonOf
    "Height"
    (object [field "height" integer])
    (\h -> E.pairs (E.pair "height" (E.int h)))
    (A.withObject "Height" (A..: "height"))

-- | Objects in a list in a field, each with its words streamed: so many
-- objects of so many words.
longNested :: Endpoint () (Stream (Part Int Text))
longNested =
  get
    "Objects of words"
    (segment "nested")
    (jsonStream nestedJson (InField "blocks" (ArrayOfParts (Headed heightJson "words" (ArrayOf wordJson)))))

nestedObjects, nestedWords :: Int
nestedObjects = 50
nestedWords = total `div` (nestedObjects * 1002)

-- | A page of one item, so many times.
pages :: Int -> a -> Stream a
pages n x = stream (replicate n (return [x]))

server :: [Handled ToyError]
server =
  [ Handled longList $ \() -> ok (pages (total `div` 1002) word),
    Handled jsonLinesOf $ \() -> ok (pages (total `div` 1003) word),
    Handled longBytes $ \() -> ok (pages (total `div` 1000) (BS.replicate 1000 120)),
    -- each byte is two digits of hex
    Handled longHex $ \() -> ok (pages (total `div` 2000) (BS.replicate 1000 171)),
    Handled longHexText $ \() -> ok (pages (total `div` 2000) (BS.replicate 1000 171)),
    Handled (chosen "words") $ \() -> ok (Left (streamOf ["a", "b"])),
    Handled (chosen "digits") $ \() -> ok (Right (stream [return ["\1\2"], return ["\255"]])),
    Handled longNested $ \() ->
      ok (stream (concat [return [Opens h] : replicate nestedWords (return [Inside word]) | h <- [1 .. nestedObjects]]))
  ]
  where
    word = T.replicate 1000 "x"
    ok = return . Right

-- | Run the endpoints, and a client bounded at 4 KiB.
withBounded :: (Client ToyError -> IO a) -> IO a
withBounded act = withTcpServer (endpoints toyErrors server) $ \port -> do
  let url = "http://127.0.0.1:" <> T.pack (show port) <> "/"
  newClient toyErrors defaultTransportSettings {maxAnswer = Just bound} url >>= either (fail . T.unpack) act

-- most memory live at a major collection every 5 MB above what was live
-- before, server included.
-- most memory live at a major collection every 5 MB, server included.
measured :: Client ToyError -> Endpoint () (Stream a) -> (a -> Int) -> IO (Either (Failure ToyError) (Int, Int, Int))
measured c e = measuredBy (withCall c e ())

-- | 'measured' of a stream read by a function, as 'withRpc'.
measuredBy :: ((IO (Maybe a) -> IO (Int, Int, Int)) -> IO r) -> (a -> Int) -> IO r
measuredBy reading size = reading $ \next -> do
  -- what was live before the read (the rest of the process, earlier
  -- tests included) is not the read's
  performMajorGC
  base <- fromIntegral . (.gc.gcdetails_live_bytes) <$> getRTSStats
  peak <- newIORef 0
  let loop !n !b !mark =
        next >>= \case
          Nothing -> return (n, b)
          Just x -> do
            let b' = b + size x
            when (b' >= mark) $ do
              performMajorGC
              live <- fromIntegral . (.gc.gcdetails_live_bytes) <$> getRTSStats
              modifyIORef' peak (max (live - base))
            loop (n + 1) b' (if b' >= mark then mark + 5_000_000 else mark)
  (n, b) <- loop (0 :: Int) 0 5_000_000
  (,,) n b <$> readIORef peak

-- | A toy node whose @getblock@ answers 50 MB of hex, @getrawmempool@ 50
-- MB of ids, both in pieces, and @loading@ its error: under 500, or under
-- 200 as JSON-RPC 2.0 has it, with no result.
bigNode :: Req -> IO Resp
bigNode req = return $ case A.decodeStrict req.body of
  Just (A.Object o) -> case KM.lookup "method" o of
    Just "getblock" -> chunked ("\"" : replicate (total `div` 2000) (C.replicate 2000 'a') <> ["\""])
    Just "getrawmempool" -> chunked ("[" : "\"" <> txid <> "\"" : replicate (total `div` 67) (",\"" <> txid <> "\"") <> ["]"])
    Just "loading" -> respond 500 "application/json" (failing "null")
    _ -> respond 200 "application/json" (failing "")
  _ -> respond 400 "" ""
  where
    txid = C.replicate 64 'f'
    chunked ps = Resp 200 "OK" [("Content-Type", "application/json"), ("Transfer-Encoding", "chunked")] (wrap ps)
    wrap ps = "{\"result\":" : ps <> [",\"error\":null,\"id\":0}"]
    failing result =
      "{"
        <> (if BS.null result then "" else "\"result\":" <> result <> ",")
        <> "\"error\":{\"code\":-28,\"message\":\"Loading\"},\"id\":0}"

getBlock :: Method () (Stream ByteString)
getBlock = streamMethod "getblock" "A block" (pure ()) HexString

getRawMempool :: Method () (Stream Text)
getRawMempool = streamMethod "getrawmempool" "The ids of the mempool" (pure ()) (ArrayOf wordJson)

-- | Run the toy node, and a client of JSON-RPC bounded at 4 KiB.
withBigNode :: (RpcClient -> IO a) -> IO a
withBigNode act = withTcpServer bigNode $ \port -> do
  let url = "http://127.0.0.1:" <> T.pack (show port) <> "/"
  t <- newTransport defaultTransportSettings {maxAnswer = Just bound, connectionPerCall = True} url
  either (fail . T.unpack) (\tr -> act (RpcClient tr JsonRpc10)) t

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
  it "reads hexadecimal text as bytes, as they come" $ withBounded $ \c -> do
    Right (_, b, peak) <- measured c longHexText BS.length
    b `shouldBe` total `div` 2
    peak `shouldSatisfy` fits
  it "reads either of two streams whole" $ withBounded $ \c -> do
    callStrictChoice c (chosen "words") () `shouldReturn` Right (Left ["a", "b"])
    (fmap (fmap BS.concat) <$> callStrictChoice c (chosen "digits") ()) `shouldReturn` Right (Right "\1\2\255")
  it "reads objects of a list, each with a list streamed inside, item by item" $ withBounded $ \c -> do
    let size = \case
          Opens _ -> 0
          Inside t -> T.length t
    Right (n, b, peak) <- measured c longNested size
    (n, b) `shouldBe` (nestedObjects * (1 + nestedWords), 1000 * nestedObjects * nestedWords)
    peak `shouldSatisfy` fits
  it "refuses each read whole at the bound" $ withBounded $ \c -> do
    let tooLarge = \case
          Left (AnswerTooLarge _) -> True
          _ -> False
    callStrict c longList () >>= (`shouldSatisfy` tooLarge)
    callStrict c longBytes () >>= (`shouldSatisfy` tooLarge)
    callStrict c longNested () >>= (`shouldSatisfy` tooLarge)
  it "stops early, closing the connection, when the action ends" $ withBounded $ \c -> do
    seen <- newIORef (0 :: Int)
    r <- callEach c longList () (\_ -> modifyIORef' seen (+ 1) >> (< 10) <$> readIORef seen)
    r `shouldBe` Right ()
    readIORef seen `shouldReturn` 10
  it "gives the items as a Conduit source" $ withBounded $ \c ->
    withSource c jsonLinesOf () (\src -> runConduit (src .| CL.take 3))
      `shouldReturn` Right (replicate 3 (T.replicate 1000 "x"))
  describe "the result of a call of JSON-RPC" $ do
    it "reads hex as bytes, as they come" $ withBigNode $ \c -> do
      Right (_, b, peak) <- measuredBy (withRpc c getBlock ()) BS.length
      b `shouldBe` 1000 * (total `div` 2000)
      peak `shouldSatisfy` fits
    it "reads a list item by item" $ withBigNode $ \c -> do
      Right (n, b, peak) <- measuredBy (withRpc c getRawMempool ()) T.length
      (n, b) `shouldBe` (total `div` 67 + 1, 64 * (total `div` 67 + 1))
      peak `shouldSatisfy` fits
    it "gives the error of the node, under 500 or 200" $ withBigNode $ \c -> do
      let loading = RpcFailed (RpcError (-28) "Loading" Nothing)
          callOf n = streamMethod n "" (pure ()) HexString
      rpcEach c (callOf "loading") () (\_ -> return True) `shouldReturn` Left loading
      rpcEach c (callOf "other") () (\_ -> return True) `shouldReturn` Left loading
    it "refuses it read whole at the bound" $ withBigNode $ \c ->
      rpcStrict c getBlock () `shouldReturn` Left (RpcTooLarge bound)
    it "stops early when the callback says so" $ withBigNode $ \c -> do
      seen <- newIORef (0 :: Int)
      rpcEach c getRawMempool () (\_ -> modifyIORef' seen (+ 1) >> (< 10) <$> readIORef seen) `shouldReturn` Right ()
      readIORef seen `shouldReturn` 10
