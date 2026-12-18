-- | Compiling blobs on disk, under the dist directory (@djabba-dist@).
--
-- Every checked blob gets its own directory,
-- @djabba-dist/\<first 4 hash chars\>/\<hash\>/@, holding the source
-- (@M_\<hash\>.hs@ or @.ts@) and what the compiler made of it
-- (@M_\<hash\>.hi@ and @.o@, or @M_\<hash\>.d.ts@). Those products are also
-- the record that the blob compiles: a directory is removed again if the
-- compiler rejects its source.
--
-- A root is compiled as a whole into @djabba-dist/\<root name\>/@.
module Djabba.Compile
  ( Build (..)
  , blobDistDir
  , checkCandidate
  , ensureCompiled
  , removeBlobDist
  , compileRoot
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (filterM, forM_, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Aeson (Value, object, (.=))
import Data.Aeson qualified as A
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Char (isAlphaNum)
import Data.List (sort)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Djabba.Blob
import Djabba.Codegen
import Djabba.DB
import Djabba.Types
import System.Directory
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (<.>), (</>))
import System.IO (hClose)
import System.IO.Temp (withSystemTempFile)
import System.Process

data Compiler = Ghc | Tsc
  deriving stock (Eq)

compilerFor :: Text -> Maybe Compiler
compilerFor = \case
  "text/x-haskell" -> Just Ghc
  "text/typescript" -> Just Tsc
  _ -> Nothing

-- | @\<dist\>/_\<first 4 hash chars\>/\<hash\>@. The underscore keeps
-- these directories apart from the roots' ('checkRootName').
blobDistDir :: FilePath -> Hash -> FilePath
blobDistDir dist (Hash h) = dist </> ('_' : T.unpack (T.take 4 h)) </> T.unpack h

-- | Remove a blob's dist directory (and its prefix directory, if now empty).
removeBlobDist :: FilePath -> Hash -> IO ()
removeBlobDist dist h = do
  let dir = blobDistDir dist h
  removePathForcibly dir
  -- Fails, harmlessly, when the prefix directory is missing or not empty.
  void (try (removeDirectory (takeDirectory dir)) :: IO (Either SomeException ()))

-- | The compiler's products for a blob; all present means it compiled.
products :: FilePath -> Compiler -> Hash -> [FilePath]
products dist c h =
  [blobDistDir dist h </> ("M_" <> T.unpack (unHash h)) <.> ext | ext <- exts]
  where
    exts = case c of
      Ghc -> ["hi", "o"]
      Tsc -> ["d.ts"]

isCompiled :: FilePath -> Compiler -> Hash -> IO Bool
isCompiled dist c h = and <$> mapM doesFileExist (products dist c h)

-- | Where and how code is compiled.
data Build = Build
  { buildDist :: FilePath
  -- ^ The dist directory (@djabba-dist@).
  , buildGhcPackages :: [Text]
  -- ^ The packages Haskell code may import from. GHC must have them.
  , buildGhcPackageEnv :: Maybe FilePath
  -- ^ A GHC package environment file (absolute), such as cabal writes for
  -- a project: its package databases are used and its packages are
  -- visible too.
  }

-- | Flags for every GHC run: only the configured packages visible (what
-- inferior agents are told they may import from), and those of the
-- configured package environment file. No other environment file is
-- picked up.
ghcFlags :: Build -> [String]
ghcFlags build =
  ["-package-env", maybe "-" id (buildGhcPackageEnv build), "-hide-all-packages"]
    ++ concat [["-package", T.unpack p] | p <- buildGhcPackages build]
    ++ ["-fdiagnostics-color=never", "-v0"]

-- | A dynamically linked GHC runs Template Haskell splices by loading
-- dynamic object files, so a splice that runs another blob's code needs
-- that blob compiled both ways.
ghcDynamicFlags :: IO [String]
ghcDynamicFlags = do
  info <- try (readProcess "ghc" ["--info"] "") :: IO (Either SomeException String)
  pure ["-dynamic-too" | Right s <- [info], "(\"GHC Dynamic\",\"YES\")" `T.isInfixOf` T.pack s]

tsOptions :: [(A.Key, Value)]
tsOptions =
  [ "strict" .= True
  , "target" .= ("es2022" :: Text)
  , "module" .= ("es2022" :: Text)
  , "moduleResolution" .= ("bundler" :: Text)
  , "declaration" .= True
  , "skipLibCheck" .= True
  ]

data Ran = Missing | Failed Text | Ok

-- | Run a compiler in a directory, capturing everything it prints.
run :: String -> [String] -> FilePath -> IO Ran
run exe args dir =
  findExecutable exe >>= \case
    Nothing -> pure Missing
    Just path -> withSystemTempFile "djabba-compile.log" $ \logFile h -> do
      (_, _, _, ph) <-
        createProcess
          (proc path args) {cwd = Just dir, std_in = NoStream, std_out = UseHandle h, std_err = UseHandle h}
      code <- waitForProcess ph
      hClose h
      out <- TE.decodeUtf8Lenient <$> BS.readFile logFile
      pure $ case code of
        ExitSuccess -> Ok
        ExitFailure n -> Failed (T.pack exe <> " failed (exit " <> T.pack (show n) <> "):\n" <> T.strip out)

-- | Of these blobs, the ones with the given media type.
ofMediaType :: Conn -> Text -> [Hash] -> IO [Hash]
ofMediaType conn mt = filterM (fmap (maybe False ((== mt) . blobMediaType)) . getBlob conn)

-- | Check that would-be blob content compiles, before it is stored.
-- Returns its hash. Content that is neither Haskell nor TypeScript is not
-- checked. Its children must be stored blobs; they are compiled first if
-- they have not been already.
--
-- A missing @ghc@ is an error. A missing @tsc@ only skips the check.
checkCandidate :: (Text -> IO ()) -> Conn -> Build -> Text -> ByteString -> [Hash] -> IO (Either Text Hash)
checkCandidate logger conn build0 mediaType content children = runExceptT $ do
  let h = hashBytes content
  forM_ (compilerFor mediaType) $ \c -> do
    dist <- liftIO (makeAbsolute (buildDist build0))
    let build = build0 {buildDist = dist}
    done <- liftIO (isCompiled dist c h)
    unless done $ do
      direct <- liftIO (ofMediaType conn mediaType children)
      mapM_ (ExceptT . ensureCompiled logger conn build) direct
      deps <- liftIO (ofMediaType conn mediaType =<< blobClosure conn children)
      let dir = blobDistDir dist h
          (file, text, _) = sourceFile h mediaType content
      ran <- liftIO $ do
        removePathForcibly dir
        createDirectoryIfMissing True dir
        BS.writeFile (dir </> file) (TE.encodeUtf8 text)
        case c of
          Ghc -> do
            dyn <- ghcDynamicFlags
            run "ghc" (ghcFlags build ++ dyn ++ ["-c", "-i"] ++ ["-i" <> blobDistDir dist d | d <- deps] ++ [file]) dir
          Tsc -> do
            -- rootDirs makes `./M_<hash>` resolve across the blobs' directories.
            BL.writeFile (dir </> "tsconfig.json") . A.encode $
              object
                [ "compilerOptions"
                    .= object
                      ( tsOptions
                          ++ [ "emitDeclarationOnly" .= True
                             , "rootDirs" .= ("." : map (blobDistDir dist) deps)
                             ]
                      )
                , "files" .= [file]
                ]
            run "tsc" ["-p", "tsconfig.json"] dir
      case (ran, c) of
        (Ok, _) -> pure ()
        (Failed e, _) -> liftIO (removeBlobDist dist h) >> throwE e
        (Missing, Ghc) -> do
          liftIO (removeBlobDist dist h)
          throwE "ghc was not found on PATH; it is needed to check Haskell code"
        (Missing, Tsc) -> liftIO $ do
          removeBlobDist dist h
          logger "tsc was not found on PATH; TypeScript code is not being checked"
  pure h

-- | Make sure a stored blob is compiled in the dist directory.
ensureCompiled :: (Text -> IO ()) -> Conn -> Build -> Hash -> IO (Either Text ())
ensureCompiled logger conn build h =
  getBlob conn h >>= \case
    Nothing -> pure (Left ("no such blob: " <> unHash h))
    Just b -> void <$> checkCandidate logger conn build (blobMediaType b) (blobContent b) (blobChildren b)

writeText :: FilePath -> Text -> IO ()
writeText path = BS.writeFile path . TE.encodeUtf8

-- | Root names become directories next to the hash-prefix directories.
checkRootName :: Text -> Either Text ()
checkRootName name
  | T.null name || T.all (== '.') name || not (T.all ok name) =
      Left ("root name cannot be used as a directory name (use letters, digits, - _ .): " <> name)
  | name `elem` ["Main", "Main.hs", "Main.hi", "Main.o", "main.ts", "main.js", "main.d.ts", "bundle.js", "bundle.css", "index.html", "node_modules", "tsconfig.json"] || any (`T.isPrefixOf` name) ["M_", "C_"] =
      Left ("root name clashes with a file in its own directory: " <> name)
  | "_" `T.isPrefixOf` name =
      Left ("root name must not start with _, which marks the hash-prefix directories in the dist directory: " <> name)
  | otherwise = Right ()
  where
    ok ch = isAlphaNum ch || ch `elem` ("-_." :: String)

-- | Compile a root into @\<dist\>/\<root name\>/@.
--
-- Haskell: a @Main.hs@ is generated whose @main@ is the @x@ of the root's
-- Haskell blob (there must be exactly one, and its @x@ must be an @IO@
-- action), and @ghc --make -j@ builds an executable named after the root,
-- linked with the threaded runtime. The modules are not copied: GHC is
-- pointed at each blob's own dist directory with @-i@, so what realize
-- compiled is reused.
--
-- TypeScript: the modules are written into the root's directory, a @main.ts@ is generated that calls the @x@ of the root's
-- TypeScript blob (there must be exactly one, and its @x@ must be callable
-- with no arguments) and @tsc@ compiles everything to @.js@. If @esbuild@
-- is on @PATH@ it bundles @main.js@, the modules and any npm packages they
-- import into @bundle.js@. An @index.html@ is written that loads
-- @bundle.js@, or @main.js@ when there is no bundle.
--
-- Progress is reported in steps: one for each Haskell module, one for
-- linking them, one for @tsc@ and one for bundling.
compileRoot :: (Int -> Int -> Text -> IO ()) -> Conn -> Actor -> Build -> Root -> IO (Either Text Value)
compileRoot progress conn actor build root = runExceptT $ do
  ExceptT (pure (checkRootName (rootName root)))
  dist <- liftIO (makeAbsolute (buildDist build))
  let dir = dist </> T.unpack (rootName root)
  blobs <- liftIO (fmap catMaybes . mapM (getBlob conn) =<< blobClosure conn (rootBlobs root))
  let files = [(b, sourceFile (blobHash b) (blobMediaType b) (blobContent b)) | b <- blobs]
      named mt = sort [name | (b, (name, _, _)) <- files, blobMediaType b == mt]
      hsFiles = named "text/x-haskell"
      tsFiles = named "text/typescript"
      stem = takeWhile (/= '.')
      isHs b = blobMediaType b == "text/x-haskell"
      -- Haskell is compiled where realize put it, not copied here.
      copied = [f | f@(b, _) <- files, not (isHs b)]
  liftIO $ do
    createDirectoryIfMissing True dir
    -- Drop what earlier compiles of this root left for blobs no longer in it.
    old <- listDirectory dir
    forM_ old $ \f ->
      when (take 2 f `elem` ["M_", "C_"] && stem f `notElem` [stem name | (_, (name, _, _)) <- copied]) $
        removePathForcibly (dir </> f)
    -- Only touch files that changed, so the compilers can skip the rest.
    forM_ copied $ \(b, (name, text, binary)) -> do
      let bytes = maybe (TE.encodeUtf8 text) (const (blobContent b)) binary
          path = dir </> name
      same <- doesFileExist path >>= \e -> if e then (== bytes) <$> BS.readFile path else pure False
      unless same (BS.writeFile path bytes)
  let hsSteps = if null hsFiles then 0 else length hsFiles + 1
      total = hsSteps + (if null tsFiles then 0 else 2)
      step n what =
        liftIO . progress n total $
          T.pack (show n) <> " of " <> T.pack (show total) <> " steps done: " <> what
  step 0 "compiling"
  -- The program's entry point is the `x` of the root's own Haskell blob.
  let exe = T.unpack (rootName root)
      hsRoots = [blobHash b | b <- blobs, blobHash b `elem` rootBlobs root, blobMediaType b == "text/x-haskell"]
  unless (null hsFiles) $ do
    entry <- case hsRoots of
      [h] -> pure ("M_" <> unHash h)
      [] -> throwE "the root holds no Haskell blob itself, so there is nothing to use as main"
      hs ->
        throwE $
          "the root holds several Haskell blobs, so there is no single main: "
            <> T.intercalate ", " (map unHash hs)
    liftIO . BS.writeFile (dir </> "Main.hs") . TE.encodeUtf8 . T.unlines $
      [ "module Main (main) where"
      , ""
      , "import qualified " <> entry
      , ""
      , "main = " <> entry <> ".x"
      ]
    -- The modules stay in their own dist directories, which realize has
    -- usually compiled already; GHC finds them, and their .hi and .o,
    -- through -i.
    let hsBlobs = [blobHash b | b <- blobs, isHs b]
        absBuild = build {buildDist = dist}
    forM_ (zip [1 ..] hsBlobs) $ \(n, h) -> do
      ExceptT (ensureCompiled (const (pure ())) conn absBuild h)
      step n ("compiled M_" <> unHash h)
    dyn <- liftIO ghcDynamicFlags
    liftIO (run "ghc" (ghcFlags build ++ dyn ++ ["--make", "-j", "-threaded", "-rtsopts", "-with-rtsopts=-N", "-i"] ++ ["-i" <> blobDistDir dist h | h <- hsBlobs] ++ ["-o", exe, "Main.hs"]) dir) >>= \case
      Ok -> pure ()
      Failed e -> throwE e
      Missing -> throwE "ghc was not found on PATH"
    step hsSteps ("linked " <> T.pack exe)
  -- Likewise for TypeScript: the app starts by calling the `x` of the
  -- root's own TypeScript blob.
  let tsRoots = [blobHash b | b <- blobs, blobHash b `elem` rootBlobs root, blobMediaType b == "text/typescript"]
  unless (null tsFiles) $ do
    entry <- case tsRoots of
      [h] -> pure ("M_" <> unHash h)
      [] -> throwE "the root holds no TypeScript blob itself, so there is nothing to use as the entry point"
      hs ->
        throwE $
          "the root holds several TypeScript blobs, so there is no single entry point: "
            <> T.intercalate ", " (map unHash hs)
    liftIO $ do
      writeText (dir </> "main.ts") $
        T.unlines ["import * as " <> entry <> " from \"./" <> entry <> "\";", "", entry <> ".x();"]
      BL.writeFile (dir </> "tsconfig.json") . A.encode $
        object ["compilerOptions" .= object tsOptions, "files" .= (tsFiles ++ ["main.ts"])]
    liftIO (run "tsc" ["-p", "tsconfig.json"] dir) >>= \case
      Ok -> pure ()
      Failed e -> throwE e
      Missing -> throwE "tsc was not found on PATH; it is needed to compile TypeScript modules"
    step (hsSteps + 1) "compiled the TypeScript modules"
    liftIO $ do
      removePathForcibly (dir </> "bundle.js")
      removePathForcibly (dir </> "bundle.css")
      -- Browsers load modules by URL, so the imports need their extension.
      let mods = [T.pack (stem f) | f <- tsFiles]
          withExt js = foldr (\m -> T.replace ("\"./" <> m <> "\"") ("\"./" <> m <> ".js\"")) js mods
      forM_ ("main" : map T.unpack mods) $ \m -> do
        let path = dir </> m <.> "js"
        js <- TE.decodeUtf8Lenient <$> BS.readFile path
        writeText path (withExt js)
    -- One file with everything in it, npm packages included, if we can.
    bundled <-
      liftIO (run "esbuild" ["main.js", "--bundle", "--format=esm", "--log-level=warning", "--define:process.env.NODE_ENV=\"production\"", "--outfile=bundle.js"] dir) >>= \case
        Ok -> pure True
        Failed e -> throwE e
        Missing -> pure False
    step (hsSteps + 2) (if bundled then "bundled" else "no esbuild, so no bundle")
    liftIO $ do
      let script = if bundled then "bundle.js" else "main.js" :: Text
      -- esbuild writes the stylesheets the modules import next to the bundle.
      styled <- doesFileExist (dir </> "bundle.css")
      writeText (dir </> "index.html") $
        T.unlines . concat $
          [ [ "<!doctype html>"
            , "<html>"
            , "  <head>"
            , "    <meta charset=\"utf-8\">"
            , "    <title>" <> rootName root <> "</title>"
            ]
          , ["    <link rel=\"stylesheet\" href=\"./bundle.css\">" | styled]
          , [ "  </head>"
            , "  <body>"
            , "    <script type=\"module\" src=\"./" <> script <> "\"></script>"
            , "  </body>"
            , "</html>"
            ]
          ]
  liftIO (audit conn actor ("compile root " <> rootName root <> " to " <> T.pack dir))
  pure $
    object
      [ "dir" .= dir
      , "haskell_modules" .= length hsFiles
      , "executable" .= if null hsFiles then Nothing else Just (dir </> exe)
      , "typescript_modules" .= length tsFiles
      , "index_html" .= if null tsFiles then Nothing else Just (dir </> "index.html")
      , "files" .= [(if isHs b then blobDistDir dist (blobHash b) else dir) </> name | (b, (name, _, _)) <- files]
      ]
