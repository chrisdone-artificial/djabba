-- | Running an inferior Claude Code process, locked down.
--
-- The inferior agent:
--
-- * gets its prompt from a file (piped to stdin);
-- * runs in an empty, throwaway working directory;
-- * has every built-in tool removed (@--tools ""@: no Read, Bash, Edit, Web…),
--   so it cannot read the file system;
-- * loads no settings, CLAUDE.md, skills, plugins or MCP servers other than
--   a one-off @--mcp-config@ naming djabba's hermetic MCP for this session
--   (@--strict-mcp-config@, @--setting-sources ""@, @--disable-slash-commands@,
--   and @--bare@ when an API key is available);
-- * has a replaced system prompt, and is only allowed to call the
--   hermetic tools (@--allowedTools@ + @--permission-mode dontAsk@);
-- * sees a whitelisted environment only.
module Djabba.Inferior
  ( InferiorConfig (..)
  , defaultInferiorConfig
  , InferiorResult (..)
  , runInferior
  ) where

import Control.Monad (forM_)
import Data.Aeson (object, (.=))
import Data.Aeson qualified as A
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (copyFile, createDirectoryIfMissing, makeAbsolute)
import System.Environment (getEnvironment, getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO
import System.IO.Temp (withSystemTempDirectory)
import System.Process
import System.Timeout (timeout)

data InferiorConfig = InferiorConfig
  { icClaude :: FilePath
  -- ^ The claude executable.
  , icModel :: Maybe Text
  , icBare :: Maybe Bool
  -- ^ Use @--bare@. 'Nothing' means: only if ANTHROPIC_API_KEY is set
  -- (bare mode never reads OAuth credentials).
  , icMaxBudgetUsd :: Maybe Double
  , icTimeoutSecs :: Int
  , icPassEnv :: [String]
  -- ^ Extra environment variables to pass through.
  , icLogDir :: Maybe FilePath
  -- ^ Where to keep prompt/stdout/stderr of each run.
  }
  deriving stock (Show)

defaultInferiorConfig :: InferiorConfig
defaultInferiorConfig =
  InferiorConfig
    { icClaude = "claude"
    , icModel = Nothing
    , icBare = Nothing
    , icMaxBudgetUsd = Nothing
    , icTimeoutSecs = 600
    , icPassEnv = []
    , icLogDir = Nothing
    }

data InferiorResult = InferiorResult
  { irExit :: Maybe ExitCode
  -- ^ 'Nothing' if it timed out and was killed.
  , irStdout :: Text
  , irStderr :: Text
  }
  deriving stock (Show)

-- | Environment variables an inferior agent may see.
baseEnvWhitelist :: [String]
baseEnvWhitelist =
  [ "HOME"
  , "PATH"
  , "USER"
  , "LOGNAME"
  , "LANG"
  , "LC_ALL"
  , "TMPDIR"
  , "SSL_CERT_FILE"
  , "NIX_SSL_CERT_FILE"
  , "ANTHROPIC_API_KEY"
  , "ANTHROPIC_BASE_URL"
  , "CLAUDE_CODE_OAUTH_TOKEN"
  , "CLAUDE_CONFIG_DIR"
  , "CLAUDE_CODE_USE_BEDROCK"
  , "CLAUDE_CODE_USE_VERTEX"
  , "AWS_REGION"
  , "AWS_PROFILE"
  , "ANTHROPIC_VERTEX_PROJECT_ID"
  , "CLOUD_ML_REGION"
  ]

-- | Run one inferior agent.
runInferior
  :: InferiorConfig
  -> FilePath
  -- ^ Database path (passed to the hermetic MCP).
  -> [String]
  -- ^ More global options for the hermetic MCP (absolute paths only: it
  -- runs in another directory).
  -> Text
  -- ^ Hermetic session token.
  -> [Text]
  -- ^ Hermetic tool names.
  -> Text
  -- ^ System prompt.
  -> Text
  -- ^ Prompt.
  -> IO InferiorResult
runInferior InferiorConfig {..} dbPath hermeticArgs token toolNames systemPrompt prompt =
  withSystemTempDirectory "djabba-inferior" $ \tmp -> do
    let ctl = tmp </> "ctl"
        work = tmp </> "work"
        promptFile = ctl </> "prompt.md"
        mcpFile = ctl </> "mcp.json"
        outFile = ctl </> "stdout.json"
        errFile = ctl </> "stderr.txt"
    createDirectoryIfMissing True ctl
    createDirectoryIfMissing True work
    self <- getExecutablePath
    db <- makeAbsolute dbPath
    TIO.writeFile promptFile prompt
    BL.writeFile mcpFile . A.encode $
      object
        [ "mcpServers"
            .= object
              [ "djabba"
                  .= object
                    [ "type" .= ("stdio" :: Text)
                    , "command" .= self
                    , "args" .= (["--db", T.pack db] ++ map T.pack hermeticArgs ++ ["hermetic-mcp", "--session", token])
                    ]
              ]
        ]
    parentEnv <- getEnvironment
    let wanted = baseEnvWhitelist ++ icPassEnv
        env =
          [(k, v) | (k, v) <- parentEnv, k `elem` wanted]
            ++ [ ("DISABLE_AUTOUPDATER", "1")
               , ("DISABLE_TELEMETRY", "1")
               , ("DISABLE_ERROR_REPORTING", "1")
               , ("CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC", "1")
               , -- Load MCP tools eagerly: deferred tools would need the
                 -- ToolSearch built-in, which --tools "" removes.
                 ("ENABLE_TOOL_SEARCH", "false")
               , -- No claude.ai connectors in the inferior's world.
                 ("ENABLE_CLAUDEAI_MCP_SERVERS", "false")
               ]
        hasApiKey = isJust (lookup "ANTHROPIC_API_KEY" env)
        bare = fromMaybe hasApiKey icBare
        args =
          [ "--print"
          , "--output-format"
          , "json"
          , "--no-session-persistence"
          , "--strict-mcp-config"
          , "--mcp-config"
          , mcpFile
          , "--tools"
          , ""
          , "--allowedTools"
          , T.unpack (T.intercalate "," ["mcp__djabba__" <> n | n <- toolNames])
          , "--permission-mode"
          , "dontAsk"
          , "--setting-sources"
          , ""
          , "--disable-slash-commands"
          , "--system-prompt"
          , T.unpack systemPrompt
          ]
            ++ ["--bare" | bare]
            ++ maybe [] (\m -> ["--model", T.unpack m]) icModel
            ++ maybe [] (\b -> ["--max-budget-usd", show b]) icMaxBudgetUsd
    exit <-
      withFile promptFile ReadMode $ \hin ->
        withFile outFile WriteMode $ \hout ->
          withFile errFile WriteMode $ \herr -> do
            (_, _, _, ph) <-
              createProcess
                (proc icClaude args)
                  { cwd = Just work
                  , env = Just env
                  , std_in = UseHandle hin
                  , std_out = UseHandle hout
                  , std_err = UseHandle herr
                  , new_session = True
                  }
            r <- timeout (icTimeoutSecs * 1000000) (waitForProcess ph)
            case r of
              Nothing -> do
                terminateProcess ph
                _ <- waitForProcess ph
                pure Nothing
              Just e -> pure (Just e)
    out <- readFileText outFile
    err <- readFileText errFile
    forM_ icLogDir $ \dir -> do
      createDirectoryIfMissing True dir
      forM_ [(promptFile, "prompt.md"), (mcpFile, "mcp.json"), (outFile, "stdout.json"), (errFile, "stderr.txt")] $
        \(src, name) -> copyFile src (dir </> T.unpack token <> "." <> name)
    pure (InferiorResult exit out err)
  where
    readFileText f = do
      h <- openFile f ReadMode
      hSetEncoding h utf8_bom
      t <- TIO.hGetContents h
      T.length t `seq` hClose h
      pure t
