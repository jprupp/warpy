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
-- parameters are a form in the body, named after the first with @_post@
-- added, or as 'Warpy.Endpoint.alsoPostAs' names it. A response of JSON
-- lines ('Warpy.Response.jsonLines') has the schema of one line and
-- @x-warpy-sequence: true@, since OpenAPI 3.1 has no schema of the items of
-- a stream. A WebSocket endpoint, which OpenAPI
-- cannot describe, is an extension of its path, @x-warpy-websocket@, with
-- its parameters and the schemas of its messages each way. Every named
-- schema goes once to @components\/schemas@.
--
-- Examples are values, written by the codecs that write the real answers:
-- the codecs' own, and an endpoint's ('Warpy.Endpoint.exampleAnswers',
-- 'Warpy.Endpoint.exampleRequests', 'Warpy.Endpoint.documentError'), each
-- shown under the status and content type it is sent with.
-- 'examplesConform' checks them against their schemas. The headers of
-- errors come from the API's t'Warpy.Error.ErrorHeader's.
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
    examplesConform,
    Sample (..),
    openApiYaml,
    undocumentedTypes,

    -- * Trying the operations
    Trial (..),
    TrialRequest (..),
    trialRequests,
    trialTarget,
  )
where

import Data.Aeson (Value)
import Data.Aeson qualified as A
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as L
import Data.CaseInsensitive qualified as CI
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Read qualified as TR
import Network.HTTP.Types
  ( HeaderName,
    Method,
    Status (..),
    encodePathSegments,
    hContentType,
    methodPost,
    renderSimpleQuery,
  )
import Warpy.Endpoint (Endpoint (..), ErrorSample (..), Posted (..))
import Warpy.Error (ErrorHeader (..), Errors (..))
import Warpy.Json (Json (..))
import Warpy.Request
import Warpy.Response (Outcome (..), Outgoing (..), Response (..), bodyBytes, mediaType, sameType)
import Warpy.Schema (Problem (..), Schema (..), Shape (..), components, schemaTree, validate)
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
    alsoPosted :: !(Maybe Posted),
    -- | the endpoint's examples of answers, as the response writes them
    answerSamples :: ![Sample],
    -- | the bodies of the endpoint's examples of requests: content type and
    -- bytes
    requestSamples :: ![(ByteString, L.ByteString)],
    -- | the errors in the endpoint's own words
    errorSamples :: ![ErrorSample]
  }

-- | An example answer as it goes on the wire: its status, its content type
-- if the response gives one, and its body.
data Sample = Sample
  { status :: !Status,
    contentType :: !(Maybe ByteString),
    body :: !L.ByteString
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
        alsoPosted = e.alsoPosted,
        answerSamples =
          [ Sample out.status (lookup hContentType out.headers) b
          | x <- e.answerSamples,
            let out = e.response.send x,
            -- a stream of pages has no bytes to show: examples are in hand
            Just b <- [bodyBytes out.body]
          ],
        requestSamples = [b | x <- e.requestSamples, Right r <- [renderRequest e.request x], Just b <- [r.bodyOut]],
        errorSamples = e.errorSamples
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
openApi :: Info -> Errors e -> [Described] -> Either [Text] Tree
openApi inf apiErrors ds = case (problems, components allSchemas) of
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
    posted o = [(methodPost, n, formOperationTree) | Just n <- [postedName o]]
    idOf = operationName
    ids = concat [idOf o : maybe [] pure (postedName o) | o <- ops]
    errs = apiErrors.documented
    errorHeaders = [(h.name, h.description, h.schema, h.statuses) | h <- apiErrors.headers]
    problems =
      ["two operations are named " <> n | n <- twice ids]
        <> concatMap samplesProblems ops
        <> [ "two operations have the path and method " <> TE.decodeLatin1 m <> " " <> t
           | (m, t) <- twice [(o.method, o.template) | o <- ops]
           ]
    samplesProblems o =
      [ "an example answer of " <> where' o <> " has no content type"
      | smp <- o.answerSamples,
        Nothing <- [smp.contentType]
      ]
        <> [ "an example answer of "
               <> where' o
               <> " is "
               <> T.pack (show (statusCode smp.status))
               <> " "
               <> TE.decodeLatin1 ct
               <> ", which its response does not list"
           | smp <- o.answerSamples,
             Just ct <- [smp.contentType],
             not (any (\x -> x.status == smp.status && sameType ct x.contentType) o.outcomes)
           ]
        <> [ "an example of " <> where' o <> " cannot be shown: " <> why
           | (ct, bytes) <-
               [(ct, smp.body) | smp <- o.answerSamples, Just ct <- [smp.contentType]]
                 <> o.requestSamples
                 <> [("application/json", smp.body) | smp <- o.errorSamples],
             Left why <- [sampleTree ct bytes]
           ]
    where' o = TE.decodeLatin1 o.method <> " " <> o.template
    twice :: (Ord k) => [k] -> [k]
    twice ks = [k | (k, n) <- Map.toList (Map.fromListWith (+) [(k, 1 :: Int) | k <- ks]), n > 1]
    operationTree name o =
      operationWith name o (o.summary, o.description) (map paramTree o.params) (map (bodyTree o) o.bodies)
    formOperationTree name o =
      operationWith
        name
        o
        ( case o.alsoPosted of
            Just (PostedAs _ s d) -> (s, d)
            _ -> (o.summary, o.description)
        )
        [paramTree p | p@(place, _) <- o.params, place /= "query"]
        [formTree o [p | (place, p) <- o.params, place == "query"]]
    operationWith name o (summary', description') ps bs =
      TObject $
        [("summary", TString summary')]
          <> [("description", TString d) | Just d <- [description']]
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
          <> [ (code st, errorTree o st)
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
          <> [("content", TObject [(TE.decodeLatin1 x.contentType, mediaTree o x) | x <- xs])]
    mediaTree o x =
      TObject $
        [("schema", schemaTree x.schema)]
          -- OpenAPI 3.1 has no itemSchema: the schema is of one line
          <> [("x-warpy-sequence", TBool True) | isJsonLines x.contentType]
          <> examplesTree (orTypes (samplesOf o x))
      where
        orTypes = \case
          [] | isJsonLines x.contentType -> [TString (linesOf x.exampleValues) | not (null x.exampleValues)]
          [] -> map fromValue x.exampleValues
          own -> own
        -- the examples of the type, as a body of lines would hold them
        linesOf vs = TE.decodeUtf8 (L.toStrict (foldMap (\v -> A.encode v <> "\n") vs))
    -- the endpoint's own examples of an outcome, as trees
    samplesOf o x =
      [ t
      | smp <- o.answerSamples,
        smp.status == x.status,
        Just ct <- [smp.contentType],
        sameType ct x.contentType,
        Right t <- [sampleTree ct smp.body]
      ]
    errorTree o st =
      let own = [smp | smp <- o.errorSamples, smp.status == st]
          described' = case own of
            [] -> map fst found
            _ -> map (.meaning) own
          found = [(d, sch) | (st', d, sch) <- errs, st' == st]
          hdrs = [(n, d, sch) | (n, d, sch, sts) <- errorHeaders, st `elem` sts]
       in case (found, described') of
            ([], []) -> TObject [("description", TString "An error")]
            _ ->
              TObject $
                [("description", TString (T.intercalate "; " described'))]
                  <> [ ("headers", TObject [(headerName n, typedHeaderTree d sch) | (n, d, sch) <- hdrs])
                     | not (null hdrs)
                     ]
                  <> [ ( "content",
                         TObject
                           [ ( "application/json",
                               TObject $
                                 [("schema", schemaTree sch) | (_, sch) <- take 1 found]
                                   <> examplesTree (ownExamples own)
                             )
                           ]
                       )
                     | not (null found) || not (null own)
                     ]
    ownExamples own = [t | smp <- own, Right t <- [sampleTree "application/json" smp.body]]
    headerName = TE.decodeLatin1 . CI.original
    typedHeaderTree d sch = TObject [("description", TString d), ("schema", schemaTree sch)]
    headerTree d = TObject [("description", TString d), ("schema", TObject [("type", TString "string")])]
    -- one example is the value that Swagger UI shows and fills, alone;
    -- several are a choice, each named by its value
    examplesTree = \case
      [] -> []
      [x] -> [("example", x)]
      xs -> [examplesMap xs]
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
          <> case exampleValues p of
            -- one example is in the schema ('paramSchema')
            xs@(_ : _ : _) -> [examplesMap xs]
            _ -> []
    -- the schema of a parameter, with its one example: Swagger UI fills the
    -- field with it, even over a default, and shows no list of examples to
    -- choose from, nor a line that repeats it, as the parameter's own
    -- example or examples would
    paramSchema p =
      let base = schemaTree (if p.isRepeated then p.schema {shape = SArray p.schema} else p.schema)
          one = case exampleValues p of
            [x] -> [("example", x)]
            _ -> []
          -- an empty default says no more than leaving the parameter out
          dflt = [("default", defaultOf p.schema d) | Just d <- [p.defaultText], not (T.null d)]
       in case base of
            TObject kvs -> TObject (kvs <> dflt <> one)
            _ -> base
    bodyTree o b =
      TObject
        [ ("required", TBool True),
          ( "content",
            TObject
              [ ( TE.decodeLatin1 b.contentType,
                  TObject $
                    [("schema", schemaTree b.schema)]
                      <> case bodySamples o b of
                        -- an empty example is the empty field of a body of
                        -- text, which Swagger UI would fill with a sample of
                        -- the schema, the word "string"
                        [] | isText b.contentType -> [("example", TString "")]
                        own -> examplesTree own
                )
              ]
          )
        ]
    formTree o ps =
      let (listed, left) = formFields ps
       in TObject $
            [ ( "description",
                TString . T.unwords $
                  [ "The query parameters of the operation under",
                    TE.decodeLatin1 o.method <> ",",
                    "in a form. The optional ones without an example are not listed below, so that a trial",
                    "of the page leaves them out, as Swagger UI cannot: they may be added to the form as",
                    "well:",
                    T.intercalate ", " ["`" <> p.name <> "`" | p <- left] <> "."
                  ]
              )
            | not (null left)
            ]
              <> [ ( "content",
                     TObject
                       [ ( "application/x-www-form-urlencoded",
                           TObject [("schema", formSchema listed)]
                         )
                       ]
                   )
                 ]
    -- the schema of a form whose fields each show their example, which
    -- Swagger UI fills the field with; an empty one for a required field
    -- without, which Swagger UI would fill with a sample of its schema
    formSchema ps =
      TObject $
        [ ("type", TString "object"),
          ("properties", TObject [(p.name, withExamples' (formExamples p) (schemaTree p.schema)) | p <- ps])
        ]
          <> [("required", TArray [TString p.name | p <- ps, p.isRequired]) | any (.isRequired) ps]
    formExamples p = case exampleValues p of
      [] -> [TString ""]
      xs -> xs
    withExamples' xs = \case
      TObject kvs -> TObject (filter ((/= "examples") . fst) kvs <> [("examples", TArray xs)])
      other -> other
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
-- of numbers, an array of the items of a list, a string otherwise. A whole
-- number that a double cannot hold exactly is a string: Swagger UI reads
-- numbers as JavaScript does, and would send another number.
defaultOf :: Schema -> Text -> Tree
defaultOf s d = case s.shape of
  SInteger _ _ | Just n <- number d -> TNumber n
  SNumber | Just n <- number d -> TNumber n
  SArray _ -> TArray [TString x | x <- T.splitOn "," d, not (T.null x)]
  _ -> TString d
  where
    number :: Text -> Maybe Scientific
    number t = case TR.signed TR.decimal t of
      Right (n, rest) | T.null rest, abs n <= 2 ^ (53 :: Int) -> Just (fromInteger n)
      _ -> Nothing

-- | The examples of a parameter as the file writes them. Those of a list in
-- one parameter are arrays of its items, which Swagger UI joins with commas
-- as the style @form@ says, and those of a repeated parameter arrays of one
-- item, which it sends once: Swagger UI leaves empty the field of a list
-- whose example is a string. Other examples are strings.
exampleValues :: ParamDoc -> [Tree]
exampleValues p
  | p.isRepeated = [TArray [TString t] | t <- p.exampleTexts]
  | SArray _ <- p.schema.shape = [TArray (map TString (T.splitOn "," t)) | t <- p.exampleTexts]
  | otherwise = map TString p.exampleTexts

-- | Several examples, as a choice whose entries are named by their values,
-- shortened, so that the list that Swagger UI shows says what each is.
examplesMap :: [Tree] -> (Text, Tree)
examplesMap xs =
  ("examples", TObject [(n, TObject [("value", x)]) | (n, x) <- zip (unique (map nameOf xs)) xs])
  where
    nameOf = \case
      TString t -> short t
      x -> short (TE.decodeUtf8 (L.toStrict (A.encode (toValue x))))
    short t = if T.length t > 40 then T.take 39 t <> "\x2026" else t
    -- a name that an earlier example has is told apart by its place
    unique ns =
      [ if n `elem` take i ns then n <> " (" <> T.pack (show (i + 1)) <> ")" else n
      | (i, n) <- zip [0 :: Int ..] ns
      ]

-- | The name of an operation in the file: its own, or made of its method
-- and its path.
operationName :: Operation -> Text
operationName o = fromMaybe defaultId o.operationId
  where
    defaultId =
      T.toLower (TE.decodeLatin1 o.method)
        <> "_"
        <> T.intercalate "_" [T.filter (`notElem` ['{', '}']) s | s <- T.splitOn "/" o.template, not (T.null s)]

-- | The name of the operation under @POST@ of an endpoint answered under
-- @POST@ too, if it is.
postedName :: Operation -> Maybe Text
postedName o = case o.alsoPosted of
  Nothing -> Nothing
  Just PostedLikeGet -> Just (operationName o <> "_post")
  Just (PostedAs n _ _) -> Just n

-- | The examples of a body of an operation, as the file shows them.
bodySamples :: Operation -> BodyDoc -> [Tree]
bodySamples o b =
  [t | (ct, bytes) <- o.requestSamples, sameType ct b.contentType, Right t <- [sampleTree ct bytes]]

-- | The fields of the form of an operation answered under @POST@ too, of
-- its parameters of the query: those that the form lists, the required
-- ones and those with an example, and those that it leaves out.
formFields :: [ParamDoc] -> ([ParamDoc], [ParamDoc])
formFields ps = ([p | p <- ps, listed p], [p | p <- ps, not (listed p)])
  where
    listed p = p.isRequired || not (null p.exampleTexts)

-- | Whether a content type is text, whose body Swagger UI shows in a field.
isText :: ByteString -> Bool
isText ct = "text/" `BS.isPrefixOf` mediaType ct

-- | What the page of the reference sends for an operation of the file when
-- a reader presses __Try it out__ and __Execute__, typing nothing.
data Trial = Trial
  { -- | the name of the operation in the file
    operationId :: !Text,
    method :: !Method,
    -- | its path, as the file writes it: @\/block\/{hash}@
    template :: !Text,
    -- | the request, or the names of the parts that the page leaves blank
    -- and that the reader must fill (@body@ for the body): the page sends
    -- nothing until they are
    request :: !(Either [Text] TrialRequest)
  }
  deriving stock (Eq, Show)

-- | A request that the page sends, its texts as they are before encoding.
data TrialRequest = TrialRequest
  { -- | the segments of the path
    path :: ![Text],
    query :: ![(Text, Text)],
    headers :: ![(HeaderName, Text)],
    -- | the content type and the bytes of the body, if there is one
    body :: !(Maybe (ByteString, L.ByteString))
  }
  deriving stock (Eq, Show)

-- | The trial requests of an API: for each operation of its file, what the
-- page of the reference sends when a reader tries it without typing
-- anything. It is made from the values that 'openApi' writes, by the rules
-- that Swagger UI follows to fill the fields of a trial, as warpy's tests
-- observed them in the page (@scripts\/swagger-trials.js@):
--
-- * a parameter with one example, which the file writes in its schema, is
--   sent with it, even if it has a default;
-- * a parameter with several, which the file writes as a choice, is sent
--   with its default if the file shows one (it shows no empty default);
--   else, if it is of a fixed set of words ('Warpy.Schema.enum') and
--   required, with the first word; else with its first example;
-- * a parameter without one is sent with its default, or the first word if
--   it is a required one of a fixed set, and left out otherwise;
-- * the body is its first example ('Warpy.Endpoint.exampleRequests'); a
--   body without one is blank;
-- * the operation under @POST@ of an endpoint answered under @POST@ too
--   sends a form of the fields that it lists, each with its first example
--   (the required ones and those with an example), and its other parameters as the operation under
--   @GET@.
--
-- A required part that gets no value is blank. A server that tests each
-- request against its own handlers, and demands success, holds every
-- example of its reference to be valid on it; the operations with a blank
-- part are those whose reader must type a value.
--
-- One difference with the page is known: it fills the body of JSON that
-- has no example with a sample made from its schema, which no API chose,
-- where this says that the body is blank.
trialRequests :: [Described] -> [Trial]
trialRequests ds = concat [trials o | DescribedHttp o <- ds]
  where
    trials o =
      Trial (operationName o) o.method o.template (requestOf o [(pl, p, pageValue p) | (pl, p) <- o.params] bodyPart)
        : [ Trial n methodPost o.template (requestOf o (outside <> fields) (Just (formBody fields)))
          | Just n <- [postedName o],
            let outside = [(pl, p, pageValue p) | (pl, p) <- o.params, pl /= "query"]
                fields = [("form", p, listToMaybe p.exampleTexts) | p <- fst (formFields (queryOf o))]
          ]
      where
        bodyPart = case o.bodies of
          [] -> Nothing
          b : _ -> Just $ case [(ct, bytes) | (ct, bytes) <- o.requestSamples, sameType ct b.contentType] of
            x : _ -> Right x
            [] -> Left "body"
    queryOf o = [p | ("query", p) <- o.params]
    formBody fields =
      Right
        ( "application/x-www-form-urlencoded",
          L.fromStrict (renderSimpleQuery False [(TE.encodeUtf8 p.name, TE.encodeUtf8 v) | (_, p, Just v) <- fields])
        )
    requestOf o values bodyPart =
      case [p.name | (_, p, Nothing) <- values, p.isRequired] <> [n | Just (Left n) <- [bodyPart]] of
        [] ->
          Right
            TrialRequest
              { path = map (segmentOf values) (filter (not . T.null) (T.splitOn "/" o.template)),
                query = [(p.name, v) | ("query", p, Just v) <- values],
                headers = [(CI.mk (TE.encodeUtf8 p.name), v) | ("header", p, Just v) <- values],
                body = either (const Nothing) Just =<< bodyPart
              }
        blank -> Left blank
    segmentOf values s = case T.stripSuffix "}" =<< T.stripPrefix "{" s of
      Just n | v : _ <- [v | ("path", p, Just v) <- values, p.name == n] -> v
      _ -> s

-- | What the page sends for a parameter when the reader types nothing: see
-- 'trialRequests'.
pageValue :: ParamDoc -> Maybe Text
pageValue p = case (p.exampleTexts, p.defaultText) of
  ([x], _) -> Just x
  (_, Just d) | not (T.null d) -> Just d
  _ -> case p.schema.shape of
    SEnum ws | p.isRequired -> listToMaybe ws
    _ -> listToMaybe p.exampleTexts

-- | The target of a trial request, its path and its query encoded as an
-- HTTP request line has them: @\/block\/0000...?notx=false@.
trialTarget :: TrialRequest -> ByteString
trialTarget r =
  L.toStrict . B.toLazyByteString $
    encodePathSegments r.path
      <> (if null r.query then mempty else B.byteString (renderSimpleQuery True [(enc k, enc v) | (k, v) <- r.query]))
  where
    enc = TE.encodeUtf8

-- | An example body as the file shows it: the JSON value of a JSON body,
-- the text of any other.
sampleTree :: ByteString -> L.ByteString -> Either Text Tree
sampleTree ct bytes
  | isJson ct = fromValue <$> sampleJson bytes
  | otherwise = either (const (Left "its text is not UTF-8")) (Right . TString) (TE.decodeUtf8' (L.toStrict bytes))

-- | Whether a content type is JSON.
isJson :: ByteString -> Bool
isJson ct = mediaType ct == "application/json" || "+json" `BS.isSuffixOf` mediaType ct

-- | Whether a content type is JSON values one a line
-- ('Warpy.Response.jsonLines').
isJsonLines :: ByteString -> Bool
isJsonLines ct = mediaType ct == "application/x-ndjson"

-- | The JSON value of an example body.
sampleJson :: L.ByteString -> Either Text Value
sampleJson bytes = either (\why -> Left ("its JSON does not parse: " <> T.pack why)) Right (A.eitherDecode bytes)

-- | What is wrong with the examples of an API: each JSON example that its
-- schema refuses, the endpoint's own and the codecs', of answers, of
-- request bodies and of errors, and each error of an endpoint at a status
-- that the API's errors do not document. An example is written by the
-- codec that writes the real answers, so it is what the server sends: a
-- problem here is a schema that refuses what the server sends, which is
-- what this proves. For a test of an application, which wants it empty.
examplesConform :: Errors e -> [Described] -> [Text]
examplesConform apiErrors ds = concat [check o | DescribedHttp o <- ds]
  where
    check o =
      [ at o ("an example answer " <> code' smp.status) p
      | smp <- o.answerSamples,
        Just ct <- [smp.contentType],
        isJson ct || isJsonLines ct,
        x <- o.outcomes,
        x.status == smp.status,
        sameType ct x.contentType,
        p <- if isJsonLines ct then concatMap (against x.schema) (bodyLines smp.body) else against x.schema smp.body
      ]
        <> [ at o ("an example of the type answered " <> code' x.status) p
           | x <- o.outcomes,
             isJson x.contentType || isJsonLines x.contentType,
             v <- x.exampleValues,
             p <- validate x.schema v
           ]
        <> [ at o "an example request" p
           | (ct, bytes) <- o.requestSamples,
             isJson ct,
             b <- o.bodies,
             sameType ct b.contentType,
             p <- against b.schema bytes
           ]
        <> [ at o ("an example error " <> code' smp.status) p
           | smp <- o.errorSamples,
             (st, _, sch) <- apiErrors.documented,
             st == smp.status,
             p <- against sch smp.body
           ]
        <> [ TE.decodeLatin1 o.method
               <> " "
               <> o.template
               <> ": the error "
               <> code' smp.status
               <> " has no documentation in the API's errors"
           | smp <- o.errorSamples,
             smp.status `notElem` [st | (st, _, _) <- apiErrors.documented]
           ]
    against sch bytes = case sampleJson bytes of
      Left why -> [Problem [] why]
      Right v -> validate sch v
    bodyLines = filter (not . L.all (`elem` [32, 9, 13])) . L.split 10
    code' st = T.pack (show (statusCode st))
    at o what p =
      TE.decodeLatin1 o.method
        <> " "
        <> o.template
        <> ", "
        <> what
        <> ": "
        <> (if null p.path then "" else T.intercalate "." p.path <> ": ")
        <> p.message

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
