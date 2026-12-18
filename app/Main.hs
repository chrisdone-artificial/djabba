module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.Aeson qualified as A
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Encode.Pretty qualified as AP
import Data.ByteString.Lazy.Char8 qualified as BL
import Data.Aeson.Key qualified as K
import Data.List (intercalate, nub)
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
  , gGhcPackageEnv :: Maybe FilePath
  , gInferior :: InferiorConfig
  }

data Command
  = HostMcp
  | HermeticMcp Text
  | Call Text (Maybe String)
  | Run Text A.Object
  | Tools
  | Audit (Maybe Int)
  | Compile Text
  | RealizeRoot Text
  | Export (Maybe FilePath)
  | Import (Maybe FilePath)
  | Lock (Maybe FilePath)

main :: IO ()
main = do
  -- The tools' names and schemas do not depend on the environment.
  let specs = hostTools (Env (error "no db") (error "no runner") (error "no build") "djabba.yaml" "cli" (\_ -> pure ()) (\_ _ _ -> pure ()))
  (g, cmd) <- execParser (info (((,) <$> globalP <*> commandP specs) <**> helper) (fullDesc <> header "djabba"))
  dbPath <- maybe (maybe "djabba.db" id <$> lookupEnv "DJABBA_DB") pure (gDb g)
  dist <- makeAbsolute =<< maybe (maybe (takeDirectory dbPath </> "djabba-dist") id <$> lookupEnv "DJABBA_DIST") pure (gDist g)
  envPkgs <- maybe [] (T.words . T.pack) <$> lookupEnv "DJABBA_GHC_PACKAGES"
  pkgEnv <- traverse makeAbsolute =<< maybe (lookupEnv "DJABBA_GHC_PACKAGE_ENV") (pure . Just) (gGhcPackageEnv g)
  let build = Build dist (nub ("base" : envPkgs ++ gGhcPackages g)) pkgEnv
  bracket (openDB dbPath) closeDB $ \conn -> do
    let env =
          Env
            { envConn = conn
            , envRunInferior = claudeRunner (gInferior g) dbPath build
            , envBuild = build
            , envYaml = takeDirectory dbPath </> "djabba.yaml"
            , envActor = "host"
            , envLog = hPutStrLn stderr . ("djabba: " <>) . T.unpack
            , envProgress = \_ _ message -> hPutStrLn stderr ("djabba: " <> T.unpack message)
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
      Run name args -> runTool env {envActor = "cli"} name args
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
    <*> optional (strOption (long "ghc-package-env" <> metavar "FILE" <> help "A GHC package environment file, e.g. the .ghc.environment.* that `cabal build --write-ghc-environment-files=always` writes for a project (also $DJABBA_GHC_PACKAGE_ENV). Haskell cells are compiled against its package databases and may import from its packages."))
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

-- | A command for a host tool, named like the tool with hyphens, with one
-- option per argument in the tool's schema: a string or integer is
-- @--arg VALUE@, a boolean is a flag, a list repeats the option and a map
-- repeats it as @--arg KEY=VALUE@.
toolCommand :: Tool -> Mod CommandFields Command
toolCommand t =
  command (T.unpack (hyphens (toolName t))) $
    info (Run (toolName t) . KM.fromList . concat <$> traverse argP props) (progDesc (T.unpack (toolDescription t)))
  where
    hyphens = T.replace "_" "-"
    field k = \case A.Object o -> KM.lookup k o; _ -> Nothing
    props = maybe [] (\case A.Object o -> KM.toList o; _ -> []) (field "properties" (toolSchema t))
    required = [r | Just (A.Array rs) <- [field "required" (toolSchema t)], A.String r <- foldr (:) [] rs]
    argP (k, spec) =
      let name = K.toText k
          str f = case field f spec of Just (A.String s) -> T.unpack s; _ -> ""
          choices = [T.unpack c | Just (A.Array cs) <- [field "enum" spec], A.String c <- foldr (:) [] cs]
          desc = str "description" <> (if null choices then "" else " (" <> intercalate ", " choices <> ")")
          opt :: Mod OptionFields a
          opt = long (T.unpack (hyphens name)) <> help desc
          one p = if name `elem` required then (\v -> [(k, v)]) <$> p else maybe [] (\v -> [(k, v)]) <$> optional p
          some' f p = (\vs -> [(k, f vs) | not (null vs)]) <$> many p
          pair s = case break (== '=') s of
            (a, '=' : b) | not (null a) -> Right (K.fromString a, A.toJSON b)
            _ -> Left ("expected KEY=VALUE, not " <> s)
       in case str "type" of
            "boolean" -> (\b -> [(k, A.Bool True) | b]) <$> switch (long (T.unpack (hyphens name)) <> help desc)
            "integer" -> one (A.toJSON <$> option (auto :: ReadM Integer) (opt <> metavar "N"))
            "array" -> some' A.toJSON (strOption (opt <> metavar "VALUE") :: Parser String)
            "object" -> some' (A.Object . KM.fromList) (option (eitherReader pair) (opt <> metavar "KEY=VALUE"))
            _ -> one (A.toJSON <$> (strOption (opt <> metavar "VALUE") :: Parser String))

commandP :: [Tool] -> Parser Command
commandP specs =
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
        -- Every host tool, but for the four that have a command above.
        <> foldMap toolCommand [t | t <- specs, toolName t `notElem` ["export", "import", "lock", "realize_root"]]
        <> command
          "audit"
          ( info
              (Audit <$> optional (option auto (long "limit" <> short 'n' <> metavar "N")))
              (progDesc "Print the audit log")
          )
    )
