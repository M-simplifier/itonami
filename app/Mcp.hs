-- | A stdio adapter for tools backed by a single loaded project.
module Mcp (serve, serveOn) where

import Itonami.Json (J(..), decode, encode)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.List (find)
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified Data.Text.Encoding as UTF8
import System.IO (Handle, hFlush, hSetBinaryMode, stdin, stdout)

type Dispatch = String -> J -> Either String J
type Fields = [(String, J)]

serve :: Dispatch -> IO ()
serve = serveOn stdin stdout

-- | Read and write LF-delimited UTF-8. A tool runs in-process and receives
-- only its argument object. Each response is flushed before reading again.
serveOn :: Handle -> Handle -> Dispatch -> IO ()
serveOn input output dispatch = do
  hSetBinaryMode input True
  hSetBinaryMode output True
  receive BeforeInitialize emptyFrame
  where
    receive legacy frame = do
      chunk <- BS.hGetSome input 4096
      if BS.null chunk
        then case frame of
          Accumulating 0 _ -> pure ()
          _ -> do
            _ <- respond legacy frame
            pure ()
        else consume legacy frame chunk

    consume legacy frame chunk =
      let (prefix, suffix) = BS.break (== 10) chunk
          next = appendFrame frame prefix
      in case BS.uncons suffix of
        Nothing -> receive legacy next
        Just (_, rest) -> do
          legacy' <- respond legacy next
          consume legacy' emptyFrame rest

    respond legacy frame = do
      let (next, response) = case parseFrame frame of
            Left problem -> (legacy, Just (errorResponse Nothing problem))
            Right message -> handleMessage dispatch legacy message
      mapM_ send response
      pure next

    send response = do
      BS.hPut output (UTF8.encodeUtf8 (T.pack (encode response ++ "\n")))
      hFlush output

data Frame = Accumulating !Int [BS.ByteString] | Oversized

emptyFrame :: Frame
emptyFrame = Accumulating 0 []

appendFrame :: Frame -> BS.ByteString -> Frame
appendFrame Oversized _ = Oversized
appendFrame (Accumulating size pieces) bytes
  | total > 1024 * 1024 = Oversized
  | otherwise = Accumulating total (bytes : pieces)
  where total = size + BS.length bytes

parseFrame :: Frame -> Either RpcError J
parseFrame Oversized = Left (rpcError (-32600) "Request exceeds the 1 MiB frame limit")
parseFrame (Accumulating _ pieces) = case UTF8.decodeUtf8' (BS.concat (reverse pieces)) of
  Left _ -> Left (rpcError (-32700) "Invalid UTF-8 request")
  Right input -> case decode (T.unpack input) of
    Left problem -> Left (rpcError (-32700) problem)
    Right value -> Right value

data Legacy = BeforeInitialize | AwaitingInitialized | Ready deriving Eq
data Protocol = Current | Legacy deriving Eq

data RpcError = RpcError !Int !String (Maybe J)

rpcError :: Int -> String -> RpcError
rpcError code message = RpcError code message Nothing

invalidParams :: String -> RpcError
invalidParams = rpcError (-32602)

errorResponse :: Maybe J -> RpcError -> J
errorResponse ident (RpcError code message details) = Obj
  ([ ("jsonrpc", Str "2.0"), ("error", Obj errorFields) ] ++ idField)
  where
    idField = maybe [] (\value -> [("id", value)]) ident
    errorFields = [("code", Num (fromIntegral code)), ("message", Str message)]
      ++ maybe [] (\value -> [("data", value)]) details

handleMessage :: Dispatch -> Legacy -> J -> (Legacy, Maybe J)
handleMessage dispatch legacy (Obj fields)
  | Just (Str "2.0") <- lookup "jsonrpc" fields
  , Just (Str method) <- lookup "method" fields = case ident of
      Nothing -> (notice legacy method params, Nothing)
      Just value | validId value -> case parameters params >>= request dispatch legacy method of
        Left problem -> (legacy, Just (errorResponse ident problem))
        Right (next, body) -> (next, Just (Obj [("jsonrpc", Str "2.0"), ("id", value), ("result", Obj body)]))
      _ -> badRequest legacy Nothing
  | otherwise = badRequest legacy (ident >>= \value -> if validId value then Just value else Nothing)
  where
    ident = lookup "id" fields
    params = lookup "params" fields
handleMessage _ legacy _ = badRequest legacy Nothing

badRequest :: Legacy -> Maybe J -> (Legacy, Maybe J)
badRequest legacy ident = (legacy, Just (errorResponse ident (rpcError (-32600) "Invalid JSON-RPC request")))

validId :: J -> Bool
validId (Str _) = True
validId (Num value) = abs value <= 9007199254740991
  && snd (properFraction value :: (Integer, Double)) == 0
validId _ = False

parameters :: Maybe J -> Either RpcError Fields
parameters Nothing = Right []
parameters (Just (Obj fields)) = Right fields
parameters _ = Left (invalidParams "params must be an object")

notice :: Legacy -> String -> Maybe J -> Legacy
notice AwaitingInitialized "notifications/initialized" params
  | Right _ <- parameters params = Ready
notice legacy _ _ = legacy

protocolKey, capabilitiesKey, modernVersion, legacyVersion :: String
protocolKey = "io.modelcontextprotocol/protocolVersion"
capabilitiesKey = "io.modelcontextprotocol/clientCapabilities"
modernVersion = "2026-07-28"
legacyVersion = "2025-11-25"

legacyVersions :: [String]
legacyVersions = [legacyVersion, "2025-06-18"]

implementation, capabilities, instructions :: (String, J)
implementation = ("serverInfo", Obj [("name", Str "itonami"), ("version", Str "0.1.3.0")])
capabilities = ("capabilities", Obj [("tools", Obj [])])
instructions = ("instructions", Str "Inspect the loaded project, then use its IDs to preview and compare proposed edits in memory.")

request :: Dispatch -> Legacy -> String -> Fields -> Either RpcError (Legacy, Fields)
request dispatch legacy method params = do
  metadata <- case lookup "_meta" params of
    Nothing -> Right []
    Just (Obj fields) -> Right fields
    _ -> Left (invalidParams "_meta must be an object")
  if method == "server/discover" || any (`elem` map fst metadata) [protocolKey, capabilitiesKey]
    then do
      validateModern metadata
      body <- route dispatch Current method params
      Right (legacy, modernResult body)
    else case method of
      "initialize" -> initialize legacy params
      "ping" -> Right (legacy, [])
      _ | legacy == Ready -> do
            body <- route dispatch Legacy method params
            Right (legacy, body)
        | otherwise -> Left (invalidParams "Send MCP request metadata or complete the initialize handshake")

validateModern :: Fields -> Either RpcError ()
validateModern metadata = case (lookup protocolKey metadata, lookup capabilitiesKey metadata) of
  (Just (Str version), Just (Obj _))
    | version == modernVersion -> Right ()
    | otherwise -> Left (RpcError (-32022) "Unsupported protocol version" (Just (Obj
          [("supported", Arr [Str modernVersion]), ("requested", Str version)])))
  _ -> Left (invalidParams "MCP _meta requires protocolVersion and clientCapabilities")

modernResult :: Fields -> Fields
modernResult body = ("resultType", Str "complete")
  : ("_meta", Obj [("io.modelcontextprotocol/serverInfo", snd implementation)])
  : body

initialize :: Legacy -> Fields -> Either RpcError (Legacy, Fields)
initialize BeforeInitialize params
  | Just (Str requested) <- lookup "protocolVersion" params
  , Just (Obj _) <- lookup "capabilities" params
  , Just (Obj client) <- lookup "clientInfo" params
  , Just (Str _) <- lookup "name" client
  , Just (Str _) <- lookup "version" client =
      let version = if requested `elem` legacyVersions then requested else legacyVersion
      in Right (AwaitingInitialized, [("protocolVersion", Str version), capabilities, implementation, instructions])
initialize BeforeInitialize _ = Left (invalidParams "initialize requires protocolVersion, capabilities and clientInfo")
initialize _ _ = Left (rpcError (-32600) "The legacy connection is already initialized")

route :: Dispatch -> Protocol -> String -> Fields -> Either RpcError Fields
route _ Current "server/discover" _ = Right
  [("supportedVersions", Arr [Str modernVersion]), capabilities, instructions]
route _ _ "ping" _ = Right []
route _ _ "tools/list" params = do
  when (isJust (lookup "cursor" params)) (Left (invalidParams "Unrecognized tools cursor"))
  Right [("tools", Arr (map toolInfo tools))]
route dispatch _ "tools/call" params = do
  name <- case lookup "name" params of
    Just (Str value) -> Right value
    _ -> Left (invalidParams "tools/call requires a tool name")
  tool <- maybe (Left (invalidParams "Unknown tool")) Right (find ((== name) . toolName) tools)
  arguments <- case lookup "arguments" params of
    Nothing -> Right []
    Just (Obj fields) -> Right fields
    _ -> Left (invalidParams "Tool arguments must be an object")
  Right (toolResult (validateArguments tool arguments >> dispatch name (Obj arguments)))
route _ _ _ _ = Left (rpcError (-32601) "Method not found")

toolResult :: Either String J -> Fields
toolResult (Left message) = [("isError", Boolean True), ("content", textBlock message)]
toolResult (Right payload) = [("isError", Boolean False), ("content", textBlock (encode payload)), ("structuredContent", payload)]

textBlock :: String -> J
textBlock message = Arr [Obj [("type", Str "text"), ("text", Str message)]]

data Tool = Tool
  { toolName :: String
  , toolDescription :: String
  , requiredFields :: [String]
  , toolProperties :: Fields
  }

toolInfo :: Tool -> J
toolInfo tool = Obj
  [ ("name", Str (toolName tool))
  , ("description", Str (toolDescription tool))
  , ("inputSchema", objectSchema (requiredFields tool) (toolProperties tool))
  , ("annotations", Obj [("readOnlyHint", Boolean True), ("openWorldHint", Boolean False)])
  ]

validateArguments :: Tool -> Fields -> Either String ()
validateArguments tool arguments = do
  mapM_ (\key -> unless (isJust (lookup key arguments)) (Left ("Missing tool argument: " ++ key))) (requiredFields tool)
  mapM_ (\(key, _) -> unless (isJust (lookup key (toolProperties tool))) (Left ("Unknown tool argument: " ++ key))) arguments

objectSchema :: [String] -> Fields -> J
objectSchema required properties = Obj
  [ ("type", Str "object"), ("properties", Obj properties)
  , ("required", Arr (map Str required)), ("additionalProperties", Boolean False)
  ]

tools :: [Tool]
tools =
  [ Tool "inspect" "Get an overview or one resident's authored rules, memory and appearance." [] [who]
  , Tool "roster" "List the cast with stable IDs and home locations." [] paging
  , Tool "discover" "Find changed routes on complete days, first private stays, repeated blocks by rule (min defaults to 3), or direct reads of another person's events (who = source)."
      ["kind"] ([ticks,who,("kind",Obj [("type",Str "string"),("enum",Arr (map Str ["routes","pairs","blocks","reads"]))]),("min",number 2 1000000)] ++ paging)
  , Tool "find" "Rehearse [0,ticks). Filter attempts by actor, listener, verb, place or status (ok, blocked)." []
      ([ticks,who,("listener",string),("verb",string),("place",string),("status",string)] ++ paging)
  , Tool "explain" "Show a person's options at a tick, unsatisfied conditions, actual attempt and its evidence."
      ["who","time"] [who,("time",number 0 999999)]
  , Tool "preview_edits" "Apply edits atomically in memory and return the resulting project. Nothing is written."
      ["edits"] [("edits",edits)]
  , Tool "compare" "Find the first divergent event, changed lives, facts and failed attempt counts."
      ["edits"] [ticks,("edits",edits)]
  , Tool "explore" "Try several edit sets and return the first successful match for a verb in each."
      ["who","verb","variants"] [ticks,who,("verb",string),("variants",Obj [("type",Str "array"),("items",edits),("maxItems",Num 128)])]
  ]
  where
    number low high = Obj [("type",Str "integer"),("minimum",Num low),("maximum",Num high)]
    string = Obj [("type",Str "string")]
    who = ("who",string)
    ticks = ("ticks",number 0 1000000)
    paging = [("limit",number 1 1000),("offset",number 0 1000000)]
    path = Obj [("type",Str "array"),("items",string),("minItems",Num 1),("maxItems",Num 12)
               ,("description",Str "Object fields and stable array IDs, e.g. residents, mara, rules, carry-flour, duration.")]
    edits = Obj [("type",Str "array"),("items",objectSchema ["path","value"]
              [("path",path),("value",Obj []),("was",Obj [("description",Str "Optional exact prior value.")])])]
