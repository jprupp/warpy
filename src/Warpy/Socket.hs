-- |
-- Module      : Warpy.Socket
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- A WebSocket endpoint as a value: its path and the parameters that it
-- reads when it opens, like any endpoint, and the JSON codecs of the
-- messages each way. The server of warpy-server serves it on the same
-- router as the HTTP endpoints, so that one path can have both (the
-- store's @\/events@ is a stream of lines over HTTP and a WebSocket); the
-- client connects to it with 'Warpy.Client.connect'; the documentation
-- describes it in an extension of the OpenAPI file, @x-warpy-websocket@,
-- since OpenAPI has no WebSocket.
--
-- Both ends talk through a t'Channel', typed by what they send and what
-- they receive: the server's is @Channel down up@, the client's
-- @Channel up down@. A message that does not decode, and the end of the
-- connection, are values that 'receive' gives ('Received'), not
-- exceptions: the store answers a command it cannot read by closing with
-- 1008, and a handler decides that.
module Warpy.Socket
  ( SocketEndpoint (..),
    websocket,
    describedSocket,
    Channel (..),
    Received (..),
  )
where

import Data.Text (Text)
import Data.Word (Word16)
import Warpy.Json (Json)
import Warpy.Request (Request)

-- | A WebSocket endpoint: its path and the parameters it reads when it
-- opens, and the messages each way. @up@ goes from the client to the
-- server, @down@ from the server to the client.
data SocketEndpoint i up down = SocketEndpoint
  { summary :: !Text,
    description :: !(Maybe Text),
    tags :: ![Text],
    request :: Request i i,
    up :: Json up,
    down :: Json down
  }

-- | A WebSocket endpoint: its summary, request, and the codecs of the
-- messages that the client sends and that the server sends.
websocket :: Text -> Request i i -> Json up -> Json down -> SocketEndpoint i up down
websocket s req u d = SocketEndpoint s Nothing [] req u d

-- | Describe a WebSocket endpoint at length.
describedSocket :: Text -> SocketEndpoint i up down -> SocketEndpoint i up down
describedSocket d e = e {description = Just d}

-- | One end of an open WebSocket, which sends @out@ and receives @in'@.
data Channel out in' = Channel
  { send :: out -> IO (),
    -- | the next message, or why there is none
    receive :: IO (Received in'),
    -- | close with a code and a reason, as 1008 for a message against what
    -- the endpoint allows
    close :: Word16 -> Text -> IO ()
  }

-- | What 'receive' gives.
data Received a
  = -- | a message
    Message !a
  | -- | a message that does not decode, and why
    Garbled !Text
  | -- | the other end closed, with its code and reason; or the client
    -- ended the connection: 1009 for a message over the bound on answers
    -- ('Warpy.Client.maxAnswer'), 1002 for one that breaks the protocol
    Closed !Word16 !Text
  deriving stock (Eq, Show)
