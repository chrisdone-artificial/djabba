module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.Aeson qualified as A
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Encode.Pretty qualified as AP
import Data.ByteString.Lazy.Char8 qualified as BL
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Djabba.Compile (Build (..))
import Djabba.DB (closeDB, openDB)
import Djabba.Hermetic (runHermetic)
import Djabba.Host
import Djabba.Inferior
import Djabba.MCP (Tool (..))
import Djabba.Realize
import Options.Applicative
import System.Directory (makeAbsolute)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)

data Global = Global
  { gDb :: Maybe FilePath
  , gDist :: Maybe FilePath
  , gGhcPackages :: [Text]
  , gInferior :: InferiorConfig
  }

data Command
  = HostMcp
  | HermeticMcp Text
  | Call Text (Maybe String)
  | Tools
  | Audit (Maybe Int)
  | Compile Text
  | RealizeRoot Text
  | Export (Maybe FilePath)
  | Import (Maybe FilePath)
  | Lock (Maybe FilePath)

main :: IO ()
main = do
  (g, cmd) <- execParser (info (((,) <$> globalP <*> commandP) <**> helper) (fullDesc <> header "djabba"))
  dbPath <- maybe (maybe "djabba.db" id <$> lookupEnv "DJABBA_DB") pure (gDb g)
  dist <- makeAbsolute =<< maybe (maybe (takeDirectory dbPath </> "djabba-dist") id <$> lookupEnv "DJABBA_DIST") pure (gDist g)
  envPkgs <- maybe [] (T.words . T.pack) <$> lookupEnv "DJABBA_GHC_PACKAGES"
  let build = Build dist (nub ("base" : envPkgs ++ gGhcPackages g))
  bracket (openDB dbPath) closeDB $ \conn -> do
    let env =
          Env
            { envConn = conn
            , envRunInferior = claudeRunner (gInferior g) dbPath build
            , envBuild = build
            , envYaml = takeDirectory dbPath </> "djabba.yaml"
            , envActor = "host"
            , envLog = hPutStrLn stderr . ("djabba: " <>) . T.unpack
            }
    case cmd of
      HostMcp -> runHost env
      HermeticMcp token -> runHermetic conn build token
      Tools -> forM_ (hostTools env) $ \t -> TIO.putStrLn (toolName t <> "\n    " <> toolDescription t)
      Audit lim -> runTool env "audit_log" (maybe mempty (\n -> KM.singleton "limit" (A.toJSON n)) lim)
      Compile root -> runTool env {envActor = "cli"} "compile_root" (KM.singleton "name" (A.toJSON root))
      RealizeRoot root -> runTool env {envActor = "cli"} "realize_root" (KM.singleton "name" (A.toJSON root))
      Export path -> runTool env {envActor = "cli"} "export" (pathArg path)
      Import path -> runTool env {envActor = "cli"} "import" (pathArg path)
      Lock path -> runTool env {envActor = "cli"} "lock" (pathArg path)
      Call name margs -> do
        args <- case margs of
          Nothing -> pure mempty
          Just "-" -> decodeArgs =<< BL.getContents
          Just s -> decodeArgs (BL.pack s)
        runTool env {envActor = "cli"} name args
  where
    runTool env name args =
      case [t | t <- hostTools env, toolName t == name] of
        [] -> hPutStrLn stderr ("unknown tool: " <> T.unpack name) >> exitFailure
        t : _ ->
          toolRun t args >>= \case
            Left e -> TIO.hPutStrLn stderr e >> exitFailure
            Right v -> printText v
    pathArg = maybe mempty (KM.singleton "path" . A.toJSON)
    decodeArgs bs = case A.eitherDecode bs of
      Left e -> hPutStrLn stderr ("bad JSON arguments: " <> e) >> exitFailure
      Right o -> pure o
    printText = \case
      A.String s -> TIO.putStr s
      v -> BL.putStrLn (AP.encodePretty v)

globalP :: Parser Global
globalP =
  Global
    <$> optional (strOption (long "db" <> metavar "PATH" <> help "SQLite database (default $DJABBA_DB or ./djabba.db)"))
    <*> optional (strOption (long "dist" <> metavar "DIR" <> help "Where code is compiled (default $DJABBA_DIST or djabba-dist next to the database)"))
    <*> many (strOption (long "ghc-package" <> metavar "PKG" <> help "A package Haskell cells may import from, besides base (repeatable; also $DJABBA_GHC_PACKAGES, space-separated). GHC must have it."))
    <*> inferiorP

inferiorP :: Parser InferiorConfig
inferiorP =
  InferiorConfig
    <$> strOption (long "claude" <> metavar "EXE" <> value "claude" <> showDefault <> help "Claude Code executable for inferior agents")
    <*> optional (strOption (long "model" <> metavar "MODEL" <> help "Model for inferior agents"))
    <*> optional
      ( flag' True (long "bare" <> help "Run inferior agents with --bare (needs ANTHROPIC_API_KEY)")
          <|> flag' False (long "no-bare" <> help "Never use --bare")
      )
    <*> optional (option auto (long "max-budget-usd" <> metavar "USD" <> help "Spend cap per inferior agent"))
    <*> option auto (long "timeout" <> metavar "SECS" <> value 600 <> showDefault <> help "Timeout per inferior agent")
    <*> many (strOption (long "pass-env" <> metavar "VAR" <> help "Also pass this environment variable to inferior agents"))
    <*> optional (strOption (long "log-dir" <> metavar "DIR" <> help "Keep each inferior run's prompt/stdout/stderr here"))

commandP :: Parser Command
commandP =
  hsubparser
    ( command "host-mcp" (info (pure HostMcp) (progDesc "Serve the host MCP on stdio (for humans)"))
        <> command
          "hermetic-mcp"
          ( info
              (HermeticMcp <$> strOption (long "session" <> metavar "TOKEN" <> help "Hermetic session token"))
              (progDesc "Serve the hermetic MCP on stdio (spawned for inferior agents only)")
          )
        <> command
          "call"
          ( info
              ( Call
                  <$> strArgument (metavar "TOOL" <> help "Host tool name (see `djabba tools`)")
                  <*> optional (strArgument (metavar "JSON" <> help "Arguments as a JSON object, or - for stdin"))
              )
              (progDesc "Call a host MCP tool from the command line")
          )
        <> command
          "compile"
          ( info
              (Compile <$> strArgument (metavar "ROOT" <> help "Root name"))
              (progDesc "Compile a root into <dist>/ROOT/: an executable named ROOT for Haskell (ghc --make -j); main.js, bundle.js and index.html for TypeScript (tsc, esbuild)")
          )
        <> command
          "realize-root"
          ( info
              (RealizeRoot <$> strArgument (metavar "ROOT" <> help "Root name"))
              (progDesc "Realize the root's cells and all they depend on, one at a time, printing progress to stderr, then point the root at their outputs")
          )
        <> command
          "export"
          ( info
              (Export <$> optional (strArgument (metavar "FILE" <> help "Default: djabba.yaml next to the database")))
              (progDesc "Write every cell's metadata (not the generated code) to a YAML file, keyed by UUID")
          )
        <> command
          "import"
          ( info
              (Import <$> optional (strArgument (metavar "FILE" <> help "Default: djabba.yaml next to the database")))
              (progDesc "Create or update the cells listed in a YAML file written by export")
          )
        <> command
          "lock"
          ( info
              (Lock <$> optional (strArgument (metavar "FILE" <> help "Default: djabba.lock.yaml next to the database")))
              (progDesc "Rewrite the lock file: the output hash of every realized cell, keyed by UUID")
          )
        <> command "tools" (info (pure Tools) (progDesc "List host tools"))
        <> command
          "audit"
          ( info
              (Audit <$> optional (option auto (long "limit" <> short 'n' <> metavar "N")))
              (progDesc "Print the audit log")
          )
    )
