-- |
-- Module      : Warpy
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- JSON web APIs whose endpoints are plain values: everything that a
-- program that describes or calls an API needs, in one import.
module Warpy
  ( module Warpy.Codec,
    module Warpy.Socket,
    module Warpy.Endpoint,
    module Warpy.Error,
    module Warpy.Json,
    module Warpy.Request,
    module Warpy.Response,
    module Warpy.Schema,
    module Warpy.Client,
    module Warpy.OpenApi,
  )
where

import Warpy.Codec
import Warpy.Endpoint
import Warpy.Error
import Warpy.Json
import Warpy.Request
import Warpy.Response
import Warpy.Schema
import Warpy.Socket
import Warpy.Client
import Warpy.OpenApi
