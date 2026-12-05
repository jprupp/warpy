{-# LANGUAGE TemplateHaskell #-}

-- |
-- Module      : Warpy.Docs
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The documentation site of an API: its OpenAPI file, as JSON and YAML, and
-- a page that shows it with Swagger UI, served by the server of the API
-- under a path of its own, @\/docs\/@ unless the settings say otherwise.
--
-- = Offline, from the package
--
-- Swagger UI is in the package, in @data\/swagger-ui@, embedded in the
-- library when it is compiled: the page loads nothing from anywhere else,
-- works on a network with no way out, and shows the version that was
-- tested. It is Swagger UI 5.36.0 (Apache-2.0; its licence, its notice and
-- the licences of what its bundle holds are beside it, and go with every
-- copy). The script @scripts\/update-swagger-ui.sh@ replaces it with
-- another version, checked against the hash that npm publishes.
--
-- The page loads its files by relative paths, so that it works behind a
-- proxy that serves the API under a prefix, and the assets have the version
-- in their path, so that a browser can keep them for a year
-- (@Cache-Control: immutable@) and never mixes two versions.
--
-- = Why Swagger UI
--
-- It reads OpenAPI 3.1 and lets a reader try each endpoint from the page,
-- which is what the users of haskoin-store have had at @\/@ for years. Its
-- bundle is 1.8 MB, which is why it is in the server package and not in the
-- one that clients compile. Redoc and Scalar show a file as well and look
-- better, but Redoc cannot send a request, and Scalar's bundle is larger;
-- a viewer of warpy's own would be smaller, but would be a project of its
-- own to keep. DESIGN.md, section 8, says more.
module Warpy.Docs
  ( Site,
    site,
    swaggerUiVersion,
    answerDocs,
    docsPage,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as L
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types (hCacheControl, hContentType, hLocation, methodGet, methodHead, status200, status301)
import Network.Wai qualified as Wai
import Warpy.OpenApi (openApiJson, openApiYaml)
import Warpy.Tree (Tree)

-- | The version of the vendored Swagger UI.
swaggerUiVersion :: Text
swaggerUiVersion = "5.36.0"

-- | The documentation of an API, made when the server starts.
data Site = Site
  { -- | the path under which it is
    prefix :: ![Text],
    json :: !L.ByteString,
    yaml :: !L.ByteString,
    page :: !L.ByteString
  }

-- | The site of an OpenAPI file, under a path: @["docs"]@ for @\/docs\/@,
-- @[]@ for the root.
site :: [Text] -> Text -> Tree -> Site
site p title tree = Site p (openApiJson tree) (openApiYaml tree) (docsPage title)

-- | The answer of the site to a request, if the request is for it.
answerDocs :: Site -> Wai.Request -> Maybe Wai.Response
answerDocs s req
  | Wai.requestMethod req `notElem` [methodGet, methodHead] = Nothing
  | otherwise = case stripPrefix s.prefix (Wai.pathInfo req) of
      -- the page loads its files relatively: it must be at a path that ends
      -- in a slash
      Just []
        | not (null s.prefix) ->
            Just (Wai.responseLBS status301 [(hLocation, Wai.rawPathInfo req <> "/")] "")
        | otherwise -> Just (html s.page)
      Just [""] -> Just (html s.page)
      Just ["openapi.json"] -> Just (file "application/json" s.json)
      Just ["openapi.yaml"] -> Just (file "application/yaml" s.yaml)
      Just [dir, name]
        | dir == "swagger-ui-" <> swaggerUiVersion -> asset name
      _ -> Nothing
  where
    stripPrefix [] rest = Just rest
    stripPrefix (x : xs) (y : ys) | x == y = stripPrefix xs ys
    stripPrefix _ _ = Nothing
    html = Wai.responseLBS status200 [(hContentType, "text/html; charset=utf-8")]
    file ct = Wai.responseLBS status200 [(hContentType, ct)]
    asset = \case
      "swagger-ui-bundle.js" -> Just (immutable "text/javascript; charset=utf-8" bundleJs)
      "swagger-ui.css" -> Just (immutable "text/css; charset=utf-8" bundleCss)
      "swagger-ui-bundle.js.LICENSE.txt" -> Just (immutable "text/plain; charset=utf-8" bundleLicences)
      "LICENSE" -> Just (immutable "text/plain; charset=utf-8" licence)
      "NOTICE" -> Just (immutable "text/plain; charset=utf-8" notice)
      _ -> Nothing
    immutable ct bytes =
      Wai.responseLBS
        status200
        [(hContentType, ct), (hCacheControl, "public, max-age=31536000, immutable")]
        (L.fromStrict bytes)

-- | The page, for an API of a title.
docsPage :: Text -> L.ByteString
docsPage title =
  L.fromStrict . TE.encodeUtf8 . T.unlines $
    [ "<!DOCTYPE html>",
      "<html lang=\"en\">",
      "<head>",
      "<meta charset=\"utf-8\">",
      "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
      "<title>" <> escape title <> "</title>",
      "<link rel=\"stylesheet\" href=\"" <> assets <> "/swagger-ui.css\">",
      "</head>",
      "<body>",
      "<div id=\"swagger-ui\"></div>",
      "<script src=\"" <> assets <> "/swagger-ui-bundle.js\"></script>",
      "<script>",
      "window.ui = SwaggerUIBundle({",
      "  url: \"openapi.json\",",
      "  dom_id: \"#swagger-ui\",",
      "  deepLinking: true,",
      "  presets: [SwaggerUIBundle.presets.apis],",
      "  layout: \"BaseLayout\"",
      "});",
      "</script>",
      "</body>",
      "</html>"
    ]
  where
    assets = "swagger-ui-" <> swaggerUiVersion
    escape = T.concatMap $ \case
      '<' -> "&lt;"
      '>' -> "&gt;"
      '&' -> "&amp;"
      '"' -> "&quot;"
      c -> T.singleton c

bundleJs :: ByteString
bundleJs = $(makeRelativeToProject "data/swagger-ui/swagger-ui-bundle.js" >>= embedFile)

bundleCss :: ByteString
bundleCss = $(makeRelativeToProject "data/swagger-ui/swagger-ui.css" >>= embedFile)

licence :: ByteString
licence = $(makeRelativeToProject "data/swagger-ui/LICENSE" >>= embedFile)

notice :: ByteString
notice = $(makeRelativeToProject "data/swagger-ui/NOTICE" >>= embedFile)

bundleLicences :: ByteString
bundleLicences = $(makeRelativeToProject "data/swagger-ui/swagger-ui-bundle.js.LICENSE.txt" >>= embedFile)
