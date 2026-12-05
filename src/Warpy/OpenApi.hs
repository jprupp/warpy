-- |
-- Module      : Warpy.OpenApi
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The OpenAPI file of an API, written from its endpoint values: version
-- 3.1.1, as JSON and as YAML, keys in the order a reader expects.
--
-- = Why 3.1
--
-- Its schemas are JSON Schema 2020-12, a standard with validators in every
-- language, where 3.0 has a dialect of its own. 3.2.0 (September 2025) adds
-- what would describe a stream of lines exactly (@itemSchema@) and Swagger
-- UI reads it, but the code generators that users of an API run are still
-- on 3.0 and 3.1. The version is 'openApiVersion', one constant: moving to
-- 3.2 when the tools do is a change of a few lines.
--
-- = What it writes
--
-- One operation for each endpoint, with its parameters, its body, each
-- status of its response with its content types, schemas and examples, the
-- headers it may add, and the API's errors at the statuses that the
-- endpoint lists ('Warpy.Endpoint.errorsAt'). An endpoint answered under
-- @POST@ too ('Warpy.Endpoint.alsoPost') gets a second operation whose
-- parameters are a form in the body. A WebSocket endpoint, which OpenAPI
-- cannot describe, is an extension of its path, @x-warpy-websocket@, with
-- its parameters and the schemas of its messages each way. Every named
-- schema goes once to @components\/schemas@.
--
-- 'openApi' refuses an API whose file would be wrong, rather than write it:
-- two operations with one id, two different schemas with one name.
module Warpy.OpenApi
  ( -- * Describing an API
    Info (..),
    Contact (..),
    License (..),
    info,
    Described (..),
    Operation (..),
    SocketDoc (..),
    document,
    documentSocket,

    -- * The file
    openApiVersion,
    openApi,
    openApiJson,
    openApiYaml,
    undocumentedTypes,
  )
where

import Data.ByteString.Lazy qualified as L
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Read qualified as TR
import Network.HTTP.Types (Method, Status (..), methodPost)
import Warpy.Endpoint (Endpoint (..))
import Warpy.Json (Json (..))
import Warpy.Request
import Warpy.Response (Outcome (..), Response (..))
import Warpy.Schema (Schema (..), Shape (..), components, field, object, schemaTree)
import Warpy.Socket (SocketEndpoint (..))
import Warpy.Tree

-- | What the file says of the API as a whole: everything of a hand-written
-- file that is not about one endpoint, so that a generated file can take
-- its place.
data Info = Info
  { title :: !Text,
    version :: !Text,
    -- | in CommonMark: the text a reader sees first
    description :: !(Maybe Text),
    -- | who answers for the API
    contact :: !(Maybe Contact),
    -- | the licence of the API
    license :: !(Maybe License),
    -- | the addresses of its servers. None: the file says none, which
    -- OpenAPI reads as @\/@; the site of warpy-server then serves it with
    -- the root of the API relative to where the file is, which reaches the
    -- API behind a proxy too
    servers :: ![Text],
    -- | the tags of the endpoints, each with what it means in CommonMark,
    -- in the order the page shows them. A tag that an endpoint names and
    -- this list leaves out has no description, and a viewer shows it after
    -- these.
    tags :: ![(Text, Text)]
  }

-- | Who answers for an API: each part if known.
data Contact = Contact
  { name :: !(Maybe Text),
    url :: !(Maybe Text),
    email :: !(Maybe Text)
  }

-- | The licence of an API: its name, and where to read it.
data License = License
  { name :: !Text,
    url :: !(Maybe Text)
  }

-- | The information of an API of a title and a version, served by the
-- server that serves its file, with nothing else said.
info :: Text -> Text -> Info
info t v = Info t v Nothing Nothing Nothing [] []

-- | An endpoint as the documentation reads it, its types forgotten.
data Described
  = DescribedHttp !Operation
  | DescribedSocket !SocketDoc

-- | What the file says of an HTTP endpoint.
data Operation = Operation
  { method :: !Method,
    template :: !Text,
    summary :: !Text,
    description :: !(Maybe Text),
    tags :: ![Text],
    operationId :: !(Maybe Text),
    params :: ![(Text, ParamDoc)],
    bodies :: ![BodyDoc],
    outcomes :: ![Outcome],
    headerDocs :: ![(Text, Text)],
    errorStatuses :: ![Status],
    deprecated :: !Bool,
    alsoPosted :: !Bool
  }

-- | What the file says of a WebSocket endpoint.
data SocketDoc = SocketDoc
  { template :: !Text,
    summary :: !Text,
    description :: !(Maybe Text),
    params :: ![(Text, ParamDoc)],
    upSchema :: !Schema,
    downSchema :: !Schema
  }

-- | An endpoint for the documentation.
document :: Endpoint i o -> Described
document e =
  DescribedHttp
    Operation
      { method = e.method,
        template = pathTemplate e.request,
        summary = e.summary,
        description = e.description,
        tags = e.tags,
        operationId = e.operationId,
        params = paramsOf e.request,
        bodies = bodyOf e.request,
        outcomes = e.response.outcomes,
        headerDocs = e.response.headerDocs,
        errorStatuses = e.errorStatuses,
        deprecated = e.deprecated,
        alsoPosted = e.alsoPosted
      }

-- | A WebSocket endpoint for the documentation.
documentSocket :: SocketEndpoint i up down -> Described
documentSocket s =
  DescribedSocket
    SocketDoc
      { template = pathTemplate s.request,
        summary = s.summary,
        description = s.description,
        params = paramsOf s.request,
        upSchema = s.up.schema,
        downSchema = s.down.schema
      }

-- | The parameters of a request, each with where it goes.
paramsOf :: Request i a -> [(Text, ParamDoc)]
paramsOf r = concatMap one r.pieces
  where
    one = \case
      PCapture p _ _ -> [("path", p)]
      PQuery p _ -> [("query", p)]
      PHeader p _ _ -> [("header", p)]
      _ -> []

-- | The version of OpenAPI that the file is written in.
openApiVersion :: Text
openApiVersion = "3.1.1"

-- | The file of an API: its information, the documented errors of the API
-- (from 'Warpy.Error.documented'), and its endpoints. Or what is wrong.
openApi :: Info -> [(Status, Text, Schema)] -> [Described] -> Either [Text] Tree
openApi inf errs ds = case (problems, components allSchemas) of
  ([], Right comps) ->
    Right . TObject $
      [ ("openapi", TString openApiVersion),
        ("info", infoTree)
      ]
        <> [("servers", TArray [TObject [("url", TString u)] | u <- inf.servers]) | not (null inf.servers)]
        <> [("tags", TArray (map tagTree inf.tags)) | not (null inf.tags)]
        <> [ ("paths", TObject [(t, pathItem t) | t <- templates]),
             ("components", TObject [("schemas", TObject comps)])
           ]
  (ps, Left clashes) -> Left (ps <> ["two schemas are named " <> n | n <- clashes])
  (ps, Right _) -> Left ps
  where
    infoTree =
      TObject $
        [("title", TString inf.title), ("version", TString inf.version)]
          <> [("description", TString d) | Just d <- [inf.description]]
          <> [("contact", contactTree c) | Just c <- [inf.contact]]
          <> [("license", licenseTree l) | Just l <- [inf.license]]
    contactTree :: Contact -> Tree
    contactTree c =
      TObject [(k, TString v) | (k, Just v) <- [("name", c.name), ("url", c.url), ("email", c.email)]]
    licenseTree :: License -> Tree
    licenseTree l = TObject ([("name", TString l.name)] <> [("url", TString u) | Just u <- [l.url]])
    tagTree (n, d) = TObject [("name", TString n), ("description", TString d)]
    templates = nub (map templateOf ds)
    templateOf = \case
      DescribedHttp o -> o.template
      DescribedSocket s -> s.template
    ops = [o | DescribedHttp o <- ds]
    sockets = [s | DescribedSocket s <- ds]
    pathItem t =
      TObject $
        [ (lowerMethod m, opTree name o)
        | o <- ops,
          o.template == t,
          (m, name, opTree) <- [(o.method, idOf o, operationTree)] <> posted o
        ]
          <> [("x-warpy-websocket", socketTree s) | s <- sockets, s.template == t]
    posted o = [(methodPost, idOf o <> "_post", formOperationTree) | o.alsoPosted]
    idOf o = maybe (defaultId o) id o.operationId
    defaultId o =
      T.toLower (TE.decodeLatin1 o.method)
        <> "_"
        <> T.intercalate "_" [T.filter (`notElem` ['{', '}']) s | s <- T.splitOn "/" o.template, not (T.null s)]
    ids = concat [[idOf o] <> [idOf o <> "_post" | o.alsoPosted] | o <- ops]
    problems =
      ["two operations are named " <> n | n <- twice ids]
        <> [ "two operations have the path and method " <> TE.decodeLatin1 m <> " " <> t
           | (m, t) <- twice [(o.method, o.template) | o <- ops]
           ]
    twice :: (Ord k) => [k] -> [k]
    twice ks = [k | (k, n) <- Map.toList (Map.fromListWith (+) [(k, 1 :: Int) | k <- ks]), n > 1]
    operationTree name o = operationWith name o (map paramTree o.params) (map bodyTree o.bodies)
    formOperationTree name o =
      operationWith
        name
        o
        [paramTree p | p@(place, _) <- o.params, place /= "query"]
        [formTree [p | (place, p) <- o.params, place == "query"]]
    operationWith name o ps bs =
      TObject $
        [("summary", TString o.summary)]
          <> [("description", TString d) | Just d <- [o.description]]
          <> [("tags", TArray (map TString o.tags)) | not (null o.tags)]
          <> [("operationId", TString name)]
          <> [("parameters", TArray ps) | not (null ps)]
          <> [("requestBody", b) | b <- take 1 bs]
          <> [("responses", responsesTree o)]
          <> [("deprecated", TBool True) | o.deprecated]
    responsesTree o =
      TObject $
        [ (code st, outcomeTree o [x | x <- o.outcomes, x.status == st])
        | st <- nub (map (.status) o.outcomes)
        ]
          <> [ (code st, errorTree st)
             | st <- nub o.errorStatuses,
               st `notElem` map (.status) o.outcomes
             ]
    outcomeTree o xs =
      TObject $
        [("description", TString (T.intercalate "; " (nub [x.description | x <- xs])))]
          <> [ ( "headers",
                 TObject [(h, headerTree d) | (h, d) <- o.headerDocs]
               )
             | not (null o.headerDocs)
             ]
          <> [("content", TObject [(TE.decodeLatin1 x.contentType, mediaTree x) | x <- xs])]
    mediaTree x =
      TObject $
        [("schema", schemaTree x.schema)]
          <> examplesTree (map fromValue x.exampleValues)
    errorTree st = case [(d, s) | (st', d, s) <- errs, st' == st] of
      [] -> TObject [("description", TString "An error")]
      found ->
        TObject
          [ ("description", TString (T.intercalate "; " (map fst found))),
            ("content", TObject [("application/json", TObject [("schema", schemaTree (snd (head' found)))])])
          ]
    headerTree d = TObject [("description", TString d), ("schema", TObject [("type", TString "string")])]
    examplesTree xs =
      [ ("examples", TObject [("example" <> T.pack (show i), TObject [("value", x)]) | (i, x) <- zip [1 :: Int ..] xs])
      | not (null xs)
      ]
    head' = \case
      x : _ -> x
      [] -> ("", object [])
    paramTree (place, p) =
      TObject $
        [ ("name", TString p.name),
          ("in", TString place)
        ]
          <> [("description", TString d) | Just d <- [p.description]]
          <> [("required", TBool True) | p.isRequired]
          <> [("schema", paramSchema p)]
          <> case (p.schema.shape, p.isRepeated) of
            (_, True) -> [("style", TString "form"), ("explode", TBool True)]
            (SArray _, False) -> [("style", TString "form"), ("explode", TBool False)]
            _ -> []
          <> examplesTree (map TString p.exampleTexts)
    paramSchema p =
      let base = schemaTree (if p.isRepeated then p.schema {shape = SArray p.schema} else p.schema)
       in case (base, p.defaultText) of
            (TObject kvs, Just d) -> TObject (kvs <> [("default", defaultOf p.schema d)])
            _ -> base
    bodyTree b =
      TObject
        [ ("required", TBool True),
          ("content", TObject [(TE.decodeLatin1 b.contentType, TObject [("schema", schemaTree b.schema)])])
        ]
    formTree ps =
      TObject
        [ ( "content",
            TObject
              [ ( "application/x-www-form-urlencoded",
                  TObject [("schema", schemaTree (object [field p.name p.schema | p <- ps]))]
                )
              ]
          )
        ]
    socketTree s =
      TObject $
        [("summary", TString s.summary)]
          <> [("description", TString d) | Just d <- [s.description]]
          <> [("parameters", TArray (map paramTree s.params)) | not (null s.params)]
          <> [ ("clientMessages", schemaTree s.upSchema),
               ("serverMessages", schemaTree s.downSchema)
             ]
    allSchemas =
      concat
        [ map (.schema) o.outcomes <> map ((.schema) . snd) o.params <> map (.schema) o.bodies
        | o <- ops
        ]
        <> concat [[s.upSchema, s.downSchema] <> map ((.schema) . snd) s.params | s <- sockets]
        <> [s | (st, _, s) <- errs, st `elem` concatMap (.errorStatuses) ops]
    code st = T.pack (show st.statusCode)
    lowerMethod = T.toLower . TE.decodeLatin1

-- | The default of a parameter as its schema has it: a number for a schema
-- of numbers, a string otherwise.
defaultOf :: Schema -> Text -> Tree
defaultOf s d = case s.shape of
  SInteger _ _ | Just n <- number d -> TNumber n
  SNumber | Just n <- number d -> TNumber n
  _ -> TString d
  where
    number :: Text -> Maybe Scientific
    number t = case TR.signed TR.decimal t of
      Right (n, rest) | T.null rest -> Just (fromInteger n)
      _ -> Nothing

-- | The file as JSON.
openApiJson :: Tree -> L.ByteString
openApiJson = toJsonBytes

-- | The file as YAML.
openApiYaml :: Tree -> L.ByteString
openApiYaml = toYaml

-- | The names of the types whose schema is not written yet (a named
-- 'Warpy.Schema.anything'), for a test that wants none.
undocumentedTypes :: [Described] -> [Text]
undocumentedTypes ds =
  nub
    [ n
    | s <-
        concat [map (.schema) o.outcomes | DescribedHttp o <- ds]
          <> concat [[s.upSchema, s.downSchema] | DescribedSocket s <- ds],
      Just n <- [s.name],
      s.shape == SAny
    ]
