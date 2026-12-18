-- | A minimal Model Context Protocol server over stdio (newline-delimited
-- JSON-RPC 2.0), exposing tools only.
module Djabba.MCP
  ( Tool (..)
  , Progress
  , noProgress
  , runServer
  -- * Argument helpers
  , Args
  , reqArg
  , optArg
  -- * Schema helpers
  , schemaObject
  , pString
  , pStringEnum
  , pStringArray
  , pStringMap
  , pInt
  , pBool
  ) where

import Control.Exception (SomeException, displayException, try)
import Data.Aeson
import Data.Aeson.Encode.Pretty qualified as AP
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (parseEither)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.IO

type Args = Object

data Tool = Tool
  { toolName :: Text
  , toolDescription :: Text
  , toolSchema :: Value
  , toolRun :: Args -> IO (Either Text Value)
  -- ^ 'Left' is reported to the client as a tool error (isError = true).
  }

-- | Report how far a long-running tool has got: steps done, steps in
-- all, and a line saying so. The steps done must grow from one report to
-- the next.
type Progress = Int -> Int -> Text -> IO ()

noProgress :: Progress
noProgress _ _ _ = pure ()

reqArg :: FromJSON a => Text -> Args -> Either Text a
reqArg k o = case KM.lookup (K.fromText k) o of
  Nothing -> Left ("missing required argument: " <> k)
  Just v -> either (\e -> Left ("argument " <> k <> ": " <> T.pack e)) Right (parseEither parseJSON v)

optArg :: FromJSON a => Text -> Args -> Either Text (Maybe a)
optArg k o = case KM.lookup (K.fromText k) o of
  Nothing -> Right Nothing
  Just Null -> Right Nothing
  Just v -> either (\e -> Left ("argument " <> k <> ": " <> T.pack e)) (Right . Just) (parseEither parseJSON v)

schemaObject :: [(Text, Value)] -> [Text] -> Value
schemaObject props required =
  object
    [ "type" .= ("object" :: Text)
    , "properties" .= object [K.fromText k .= v | (k, v) <- props]
    , "required" .= required
    , "additionalProperties" .= False
    ]

pString :: Text -> Value
pString d = object ["type" .= ("string" :: Text), "description" .= d]

pStringEnum :: [Text] -> Text -> Value
pStringEnum xs d = object ["type" .= ("string" :: Text), "enum" .= xs, "description" .= d]

pStringArray :: Text -> Value
pStringArray d = object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)], "description" .= d]

pStringMap :: Text -> Value
pStringMap d =
  object
    [ "type" .= ("object" :: Text)
    , "additionalProperties" .= object ["type" .= ("string" :: Text)]
    , "description" .= d
    ]

pInt :: Text -> Value
pInt d = object ["type" .= ("integer" :: Text), "description" .= d]

pBool :: Text -> Value
pBool d = object ["type" .= ("boolean" :: Text), "description" .= d]

-- | Serve the given tools on stdin/stdout until stdin closes.
--
-- The tools are given a way to report progress. If the client asked for
-- it, by sending a @progressToken@ in the @_meta@ of its @tools/call@
-- request, each report is sent as a @notifications/progress@ before the
-- response; otherwise reports go nowhere.
runServer :: Text -> Text -> (Progress -> [Tool]) -> IO ()
runServer serverName instructions toolsWith = do
  hSetBuffering stdout LineBuffering
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  loop
  where
    loop = do
      eof <- isEOF
      if eof
        then pure ()
        else do
          line <- BC.hGetLine stdin
          if BC.null (BC.strip line) then loop else handleLine line >> loop

    tools = toolsWith noProgress

    -- The token is a string or a number, and is sent back as it came.
    progressFor params = case KM.lookup "_meta" params of
      Just (Object meta)
        | Just token <- KM.lookup "progressToken" meta
        , isToken token ->
            \done total message ->
              send $
                object
                  [ "jsonrpc" .= ("2.0" :: Text)
                  , "method" .= ("notifications/progress" :: Text)
                  , "params"
                      .= object
                        [ "progressToken" .= token
                        , "progress" .= done
                        , "total" .= total
                        , "message" .= message
                        ]
                  ]
      _ -> noProgress
    isToken = \case String _ -> True; Number _ -> True; _ -> False

    send :: Value -> IO ()
    send v = BL.hPut stdout (encode v <> "\n") >> hFlush stdout

    respond i result = send (object ["jsonrpc" .= ("2.0" :: Text), "id" .= i, "result" .= result])
    respondErr i code msg =
      send
        ( object
            [ "jsonrpc" .= ("2.0" :: Text)
            , "id" .= i
            , "error" .= object ["code" .= (code :: Int), "message" .= (msg :: Text)]
            ]
        )

    handleLine line = case eitherDecodeStrict line of
      Left e -> respondErr Null (-32700) ("parse error: " <> T.pack e)
      Right (Object o) -> handleMsg o
      Right _ -> respondErr Null (-32600) "invalid request"

    handleMsg o = do
      let mid = KM.lookup "id" o
          method = case KM.lookup "method" o of Just (String m) -> m; _ -> ""
          params = case KM.lookup "params" o of Just (Object p) -> p; _ -> KM.empty
      case mid of
        -- Notifications (no id) never get a response.
        Nothing -> pure ()
        Just i -> case method of
          "initialize" -> do
            let pv = case KM.lookup "protocolVersion" params of
                  Just (String v) -> v
                  _ -> "2025-06-18"
            respond i $
              object
                [ "protocolVersion" .= pv
                , "capabilities" .= object ["tools" .= object ["listChanged" .= False]]
                , "serverInfo" .= object ["name" .= serverName, "version" .= ("0.1.0" :: Text)]
                , "instructions" .= instructions
                ]
          "ping" -> respond i (object [])
          "tools/list" ->
            respond i $
              object
                [ "tools"
                    .= [ object
                           [ "name" .= toolName t
                           , "description" .= toolDescription t
                           , "inputSchema" .= toolSchema t
                           ]
                       | t <- tools
                       ]
                ]
          "tools/call" -> do
            let name = case KM.lookup "name" params of Just (String n) -> n; _ -> ""
                args = case KM.lookup "arguments" params of Just (Object a) -> a; _ -> KM.empty
            case [t | t <- toolsWith (progressFor params), toolName t == name] of
              [] -> respondErr i (-32602) ("unknown tool: " <> name)
              t : _ -> do
                r <- try (toolRun t args)
                let (isErr, txt) = case r of
                      Left (ex :: SomeException) -> (True, "internal error: " <> T.pack (displayException ex))
                      Right (Left e) -> (True, e)
                      Right (Right (String s)) -> (False, s)
                      Right (Right v) -> (False, TE.decodeUtf8 (BL.toStrict (AP.encodePretty v)))
                respond i $
                  object
                    [ "content" .= [object ["type" .= ("text" :: Text), "text" .= txt]]
                    , "isError" .= isErr
                    ]
          _ -> respondErr i (-32601) ("method not found: " <> method)
