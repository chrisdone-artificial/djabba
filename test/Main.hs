{-# OPTIONS_GHC -Wno-x-partial #-}

module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (unless, void)
import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Aeson.Types (Pair)
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.Text.IO qualified as TIO
import Data.IORef
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Data.Vector qualified as V
import Djabba.Blob
import Djabba.Codegen
import Djabba.Compile (Build (..))
import Djabba.DB
import Djabba.Graph
import Djabba.Hermetic
import Djabba.Host
import Djabba.Inferior
import Djabba.MCP
import Djabba.Realize
import Djabba.Refs
import Djabba.Types
import System.Directory (doesDirectoryExist, doesFileExist, findExecutable, listDirectory)
import System.Exit
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcess)

--------------------------------------------------------------------------------
-- Tiny harness

type Failures = IORef [String]

check :: Failures -> String -> Bool -> IO ()
check ref name ok = do
  putStrLn ((if ok then "  ok   " else "  FAIL ") <> name)
  unless ok (modifyIORef ref (name :))

section :: String -> IO ()
section s = putStrLn ("\n== " <> s)

isLeft' :: Either a b -> Bool
isLeft' = either (const True) (const False)

main :: IO ()
main = do
  fails <- newIORef []
  refTests fails
  codegenTests fails
  dbTests fails
  fs <- readIORef fails
  if null fs
    then putStrLn "\nall tests passed"
    else putStrLn ("\n" <> show (length fs) <> " failure(s)") >> exitFailure

--------------------------------------------------------------------------------

u1 :: UUID
u1 = fromJust (UUID.fromText "564c2ddc-24a7-43a0-bc5b-a3076fe17040")

emptyHash :: Text
emptyHash = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"

refTests :: Failures -> IO ()
refTests f = do
  section "refs"
  let t1 = "uses 564c2ddc-24a7-43a0-bc5b-a3076fe17040 and M_564c2ddc_24a7_43a0_bc5b_a3076fe17040.x."
      s1 = scanRefs ["M_"] t1
  check f "bare and module UUID refs found" (refTargets s1 == [TUuid u1])
  check f "two ref segments" (length [() | Ref _ _ <- s1] == 2)
  check f "render roundtrips" (renderSegs s1 == t1)
  check f "no match inside a longer token" (null (refTargets (scanRefs ["M_"] "x564c2ddc-24a7-43a0-bc5b-a3076fe17040")))
  check f "no match for wrong prefix" (refTargets (scanRefs ["C_"] "M_564c2ddc_24a7_43a0_bc5b_a3076fe17040") == [])
  let s2 = scanRefs ["M_"] ("M_" <> emptyHash <> ".T")
  check f "hash module ref found" (refTargets s2 == [THash (Hash emptyHash)])
  check f "css prefix ref" (refTargets (scanRefs ["C_"] ".C_564c2ddc_24a7_43a0_bc5b_a3076fe17040_card {}") == [TUuid u1])
  check f "sha256 of empty" (unHash (hashBytes "") == emptyHash)

codegenTests :: Failures -> IO ()
codegenTests f = do
  section "codegen"
  let h = Hash emptyHash
      res = Resolver (Map.fromList [(u1, h)]) [h]
  check f "translate uuid -> hash" $
    translateText Haskell res "a M_564c2ddc_24a7_43a0_bc5b_a3076fe17040.T b"
      == Right ("a M_" <> emptyHash <> ".T b")
  check f "translate bare uuid -> bare hash" $
    translateText Haskell res "see 564c2ddc-24a7-43a0-bc5b-a3076fe17040" == Right ("see " <> emptyHash)
  check f "translate rejects out-of-scope uuid" $
    isLeft' (translateText Haskell res "see 11111111-2222-4333-8444-555555555555")
  let src = "{-# LANGUAGE LambdaCase #-}\nmodule Foo where\nimport qualified M_deadbeef\nx :: M_" <> emptyHash <> ".T\nx = undefined\n"
  case assemble HaskellValue res src of
    Left e -> check f ("assemble haskell: " <> T.unpack e) False
    Right a -> do
      check f "pragma kept first" ("{-# LANGUAGE LambdaCase #-}\nimport qualified M_" `T.isPrefixOf` asmContent a)
      check f "module header dropped" (not ("module Foo" `T.isInfixOf` asmContent a))
      check f "children = referenced hashes" (asmChildren a == [h])
  check f "assemble rejects missing x" (isLeft' (assemble HaskellValue res "y = 1"))
  check f "assemble rejects foreign hash" $
    isLeft' (assemble HaskellValue res ("x = M_" <> T.replicate 64 "a" <> ".x"))
  check f "assemble haskell type" (not (isLeft' (assemble HaskellType res "data T = T Int")))
  check f "assemble ts value" (not (isLeft' (assemble TypeScriptValue res "export const x = 1;")))
  case assemble TypeScriptValue res ("export const x: M_" <> emptyHash <> ".T = 1;") of
    Right a -> check f "ts import generated" (("import * as M_" <> emptyHash) `T.isInfixOf` asmContent a)
    Left e -> check f ("assemble ts: " <> T.unpack e) False

--------------------------------------------------------------------------------
-- DB + realization with a scripted fake inferior agent

-- | A fake inferior agent: it uses the real hermetic tools. It asks for the
-- task, substitutes the first direct dependency's reference into a canned
-- source (keyed by cell name), and submits.
fakeAgent :: Conn -> Build -> IORef Int -> Map.Map Text Text -> Text -> Text -> IO InferiorResult
fakeAgent conn dist counter sources token prompt = do
  modifyIORef counter (+ 1)
  let tools = hermeticTools conn dist token
      call name args = toolRun (head [t | t <- tools, toolName t == name]) args
  Right task <- call "get_task" KM.empty
  let name = case task of
        Object o | Just (Object t) <- KM.lookup "task" o, Just (String n) <- KM.lookup "name" t -> n
        _ -> ""
      depRef = case task of
        Object o
          | Just (Array ds) <- KM.lookup "direct_dependencies" o
          , Just (Object d) <- ds V.!? 0
          , Just (String r) <- KM.lookup "reference_as" d ->
              r
        _ -> "NO_DEP"
      -- {dep}: the first direct dependency. M_PERSON: the first transitive one.
      transRef = case task of
        Object o
          | Just (Array ds) <- KM.lookup "transitive_dependencies" o
          , Just (Object d) <- ds V.!? 0
          , Just (String r) <- KM.lookup "reference_as" d ->
              T.dropEnd 2 r
        _ -> "NO_DEP"
      src = T.replace "M_PERSON" transRef (T.replace "{dep}" depRef (Map.findWithDefault "" name sources))
  unless ("# djabba task" `T.isPrefixOf` prompt) (error "prompt missing header")
  r <- call "submit" (KM.fromList [("source", String src)])
  pure (InferiorResult (Just ExitSuccess) (T.pack (show r)) "")

hostCall :: Env -> Text -> [Pair] -> IO (Either Text Value)
hostCall env name args =
  toolRun (head [t | t <- hostTools env, toolName t == name]) (KM.fromList args)

getField :: Text -> Value -> Value
getField k (Object o) = maybe Null id (KM.lookup (K.fromText k) o)
getField _ _ = Null

asUuid :: Value -> UUID
asUuid (String s) = fromJust (UUID.fromText s)
asUuid v = error ("not a uuid: " <> show v)

dbTests :: Failures -> IO ()
dbTests f = withSystemTempDirectory "djabba-test" $ \dir -> do
  section "db + realization"
  conn <- openDB (dir </> "t.db")
  counter <- newIORef 0
  reports <- newIORef []
  let reported = reverse <$> readIORef reports <* writeIORef reports []
  let sources =
        Map.fromList
          [ ("Person", "data T = T { name :: String, age :: Int }\n  deriving (Show)")
          , ("greet", "x :: {dep} -> String\nx p = \"hi \" <> show p")
          , ("other", "x :: Int\nx = 42")
          , ("main", "x :: IO ()\nx = putStrLn ({dep} (M_PERSON.T \"Ada\" 36))")
          , ("broken", "x :: Int\nx = \"not an Int\"")
          , ("TsPerson", "export type T = { name: string };")
          , ("tsGreet", "export const x = (p: {dep}): string => \"hi \" + p.name;")
          , ("tsMain", "export const x = (): void => { console.log({dep}({ name: \"Ada\" })); };")
          , ("tsBroken", "export const x: number = \"not a number\";")
          ]
  let build = Build (dir </> "dist") ["base"] Nothing
      env =
        Env
          { envConn = conn
          , envRunInferior = fakeAgent conn build counter sources
          , envBuild = build
          , envYaml = dir </> "djabba.yaml"
          , envActor = "test"
          , envLog = const (pure ())
          , envProgress = \n total message -> modifyIORef reports ((n, total, message) :)
          }

  Right personV <-
    hostCall env "define_cell" ["name" .= ("Person" :: Text), "description" .= ("A person." :: Text), "content_type" .= ("haskell-type" :: Text)]
  let person = asUuid (getField "uuid" personV)
      personMod = "M_" <> T.replace "-" "_" (UUID.toText person)
  Right greetV <-
    hostCall
      env
      "define_cell"
      [ "name" .= ("greet" :: Text)
      , "description" .= ("Greets a person (" <> UUID.toText person <> ")." :: Text)
      , "content_type" .= ("haskell-value" :: Text)
      , "attributes" .= object ["type-signature" .= (personMod <> ".T -> String")]
      ]
  let greet = asUuid (getField "uuid" greetV)
  Right otherV <-
    hostCall env "define_cell" ["name" .= ("other" :: Text), "description" .= ("unrelated" :: Text), "content_type" .= ("haskell-value" :: Text)]
  let other = asUuid (getField "uuid" otherV)

  deps <- cellDirectRefs conn greet
  check f "greet depends on Person" (deps == [person])
  bad <- hostCall env "define_cell" ["name" .= ("bad" :: Text), "description" .= ("see 11111111-2222-4333-8444-555555555555" :: Text), "content_type" .= ("haskell-value" :: Text)]
  check f "unknown reference rejected" (isLeft' bad)

  g <- cellGraph conn Dependencies greet
  check f "graph order deps-first" (map cellUuid (cgOrder g) == [person, greet])
  gd <- cellGraph conn Dependents person
  check f "dependents graph" (map cellUuid (cgOrder gd) == [person, greet])

  -- Hermetic scope before realization: prompt fails because Person isn't realized.
  tok0 <- createSession conn "test" greet
  p0 <- taskPrompt conn build tok0
  check f "hermetic refuses unrealized deps" (isLeft' p0)
  closeSession conn "test" tok0 "test"

  r <- realize env False greet
  case r of
    Left e -> check f ("realize: " <> T.unpack e) False
    Right rs -> check f "realized Person then greet" (map rCell rs == [person, greet] && all rFresh rs)
  n <- readIORef counter
  check f "two inferior runs" (n == 2)
  rep <- reported
  check f ("realize reports N of M realised: " <> show rep) $
    rep == [(0, 2, "0 of 2 realised"), (1, 2, "1 of 2 realised: Person"), (2, 2, "2 of 2 realised: greet")]

  pc <- getCellOrFail conn person
  gc' <- getCellOrFail conn greet
  let ph = fromJust (cellBlob pc)
      gh = fromJust (cellBlob gc')
  Just gb <- getBlob conn gh
  check f "blob hash is sha256 of content" (hashBytes (blobContent gb) == gh)
  check f "greet blob imports Person by hash" (("import qualified M_" <> unHash ph) `T.isInfixOf` TE.decodeUtf8 (blobContent gb))
  check f "greet blob uses Person.T by hash" (("M_" <> unHash ph <> ".T") `T.isInfixOf` TE.decodeUtf8 (blobContent gb))
  check f "greet blob child is Person blob" (blobChildren gb == [ph])
  check f "no UUIDs left in blob" (null (refUuids (scanRefs ["M_"] (TE.decodeUtf8 (blobContent gb)))))

  -- Realization compiled both blobs under the dist directory.
  let dist = dir </> "dist"
      distFile h ext = dist </> ('_' : T.unpack (T.take 4 (unHash h))) </> T.unpack (unHash h) </> ("M_" <> T.unpack (unHash h) <> ext)
  compiled <- mapM doesFileExist [distFile h ext | h <- [ph, gh], ext <- [".hs", ".hi", ".o"]]
  check f "dist has .hs/.hi/.o per blob" (and compiled)

  -- Code that does not compile is rejected and never stored.
  Right brokenV <-
    hostCall env "define_cell" ["name" .= ("broken" :: Text), "description" .= ("ill-typed" :: Text), "content_type" .= ("haskell-value" :: Text)]
  let broken = asUuid (getField "uuid" brokenV)
      brokenHash = hashBytes "x :: Int\nx = \"not an Int\"\n"
  rb <- realize env False broken
  check f "realize fails when ghc rejects the code" (isLeft' rb)
  bc <- getCellOrFail conn broken
  check f "ill-typed cell has no output" (isNothing (cellBlob bc))
  brokenStored <- blobExists conn brokenHash
  check f "ill-typed blob not stored" (not brokenStored)
  brokenDir <- doesDirectoryExist (dist </> ('_' : T.unpack (T.take 4 (unHash brokenHash))) </> T.unpack (unHash brokenHash))
  check f "ill-typed blob leaves no dist directory" (not brokenDir)
  tokB <- createSession conn "test" broken
  let submitB src = toolRun (head [t | t <- hermeticTools conn build tokB, toolName t == "submit"]) (KM.fromList [("source", String src)])
  sb <- submitB "x :: Int\nx = \"not an Int\""
  check f "hermetic submit reports the compile error" (either ("does not compile" `T.isInfixOf`) (const False) sb)
  sg <- submitB "x :: Int\nx = 7"
  check f "hermetic submit accepts code that compiles" (not (isLeft' sg))
  closeSession conn "test" tokB "test"
  Right _ <- hostCall env "delete_cell" ["uuid" .= broken]

  -- adopt_cell: existing source becomes a cell's output, with no agent.
  Right atV <-
    hostCall env "define_cell" ["name" .= ("Count" :: Text), "description" .= ("A count." :: Text), "content_type" .= ("haskell-type" :: Text)]
  let at = asUuid (getField "uuid" atV)
      atMod = "M_" <> T.replace "-" "_" (UUID.toText at)
  Right avV <-
    hostCall
      env
      "define_cell"
      [ "name" .= ("zero" :: Text)
      , "description" .= ("The zero count." :: Text)
      , "content_type" .= ("haskell-value" :: Text)
      , "attributes" .= object ["type-signature" .= (atMod <> ".T")]
      ]
  let av = asUuid (getField "uuid" avV)
      adoptCall u src = hostCall env "adopt_cell" ["uuid" .= u, "source" .= (src :: Text)]
      zeroSrc = "x :: " <> atMod <> ".T\nx = " <> atMod <> ".T 0"
  runsBefore <- readIORef counter
  early <- adoptCall av zeroSrc
  check f "adopt refuses unrealized dependencies" (either ("not realized" `T.isInfixOf`) (const False) early)
  a1 <- adoptCall at "newtype T = T Int"
  check f ("adopt a type" <> either ((": " <>) . T.unpack) (const "") a1) (not (isLeft' a1))
  a2 <- adoptCall av zeroSrc
  check f ("adopt a value" <> either ((": " <>) . T.unpack) (const "") a2) (not (isLeft' a2))
  ath <- fromJust . cellBlob <$> getCellOrFail conn at
  avh <- fromJust . cellBlob <$> getCellOrFail conn av
  Just avb <- getBlob conn avh
  check f "adopted blob refers to its dependency by hash" $
    blobChildren avb == [ath] && ("import qualified M_" <> unHash ath) `T.isInfixOf` TE.decodeUtf8 (blobContent avb)
  check f "adopt reports the hash" (either (const False) ((== toJSON avh) . getField "hash") a2)
  aBad <- adoptCall av ("x :: " <> atMod <> ".T\nx = True")
  avStill <- cellBlob <$> getCellOrFail conn av
  check f "adopt refuses code that does not compile, keeping the output" (isLeft' aBad && avStill == Just avh)
  aSame <- adoptCall at "newtype T = T Int"
  check f "adopting the same source invalidates nothing" (either (const False) ((== toJSON ([] :: [UUID])) . getField "invalidated") aSame)
  a3 <- adoptCall at "newtype T = T Int deriving (Eq)"
  avAfter <- cellBlob <$> getCellOrFail conn av
  check f "adopting other source invalidates dependents" $
    either (const False) ((== toJSON [av]) . getField "invalidated") a3 && isNothing avAfter
  -- A package environment file makes its packages importable.
  containersId <- filter (/= '\n') <$> readProcess "ghc-pkg" ["field", "containers", "id", "--simple-output"] ""
  let pkgEnvFile = dir </> "pkg.env"
      mapSrc = "import qualified Data.Map\nx :: Data.Map.Map Int Int\nx = Data.Map.empty" :: Text
      adoptWith e u = hostCall e "adopt_cell" ["uuid" .= u, "source" .= mapSrc]
      adoptWith' e u src = hostCall e "adopt_cell" ["uuid" .= u, "source" .= (src :: Text)]
  writeFile pkgEnvFile ("clear-package-db\nglobal-package-db\npackage-id " <> containersId <> "\n")
  Right amV <-
    hostCall env "define_cell" ["name" .= ("noCounts" :: Text), "description" .= ("An empty map." :: Text), "content_type" .= ("haskell-value" :: Text)]
  let am = asUuid (getField "uuid" amV)
  hidden <- adoptWith env am
  check f "a package outside the build is hidden" (isLeft' hidden)
  shown <- adoptWith env {envBuild = build {buildGhcPackageEnv = Just pkgEnvFile}} am
  check f ("a package environment file's packages are visible" <> either ((": " <>) . T.unpack) (const "") shown) (not (isLeft' shown))
  Right _ <- hostCall env "delete_cell" ["uuid" .= am]
  -- A splice may run code from another cell.
  Right thDepV <-
    hostCall env "define_cell" ["name" .= ("seven" :: Text), "description" .= ("Seven." :: Text), "content_type" .= ("haskell-value" :: Text)]
  let thDep = asUuid (getField "uuid" thDepV)
      thDepMod = "M_" <> T.replace "-" "_" (UUID.toText thDep)
  Right thV <-
    hostCall env "define_cell" ["name" .= ("spliced" :: Text), "description" .= ("Seven, spliced: " <> UUID.toText thDep :: Text), "content_type" .= ("haskell-value" :: Text)]
  let th = asUuid (getField "uuid" thV)
  Right _ <- adoptCall thDep "x :: Int\nx = 7"
  spliced <-
    adoptWith' (env {envBuild = build {buildGhcPackages = ["base", "template-haskell"]}}) th $
      "{-# LANGUAGE TemplateHaskell #-}\nimport Language.Haskell.TH.Syntax (lift)\nx :: Int\nx = $(lift " <> thDepMod <> ".x)"
  check f ("a splice runs another cell's code" <> either ((": " <>) . T.unpack) (const "") spliced) (not (isLeft' spliced))
  Right _ <- hostCall env "delete_cell" ["uuid" .= th]
  Right _ <- hostCall env "delete_cell" ["uuid" .= thDep]
  runsAfter <- readIORef counter
  check f "adopt runs no inferior agent" (runsBefore == runsAfter)
  Right _ <- hostCall env "delete_cell" ["uuid" .= av]
  Right _ <- hostCall env "delete_cell" ["uuid" .= at]

  -- TypeScript is checked the same way, when tsc is installed.
  findExecutable "tsc" >>= \case
    Nothing -> putStrLn "  skip TypeScript checks (no tsc on PATH)"
    Just _ -> do
      Right tpV <-
        hostCall env "define_cell" ["name" .= ("TsPerson" :: Text), "description" .= ("A person." :: Text), "content_type" .= ("typescript-type" :: Text)]
      let tp = asUuid (getField "uuid" tpV)
      Right tgV <-
        hostCall env "define_cell" ["name" .= ("tsGreet" :: Text), "description" .= ("Greets " <> UUID.toText tp :: Text), "content_type" .= ("typescript-value" :: Text)]
      let tg = asUuid (getField "uuid" tgV)
      Right tbV <-
        hostCall env "define_cell" ["name" .= ("tsBroken" :: Text), "description" .= ("ill-typed" :: Text), "content_type" .= ("typescript-value" :: Text)]
      let tb = asUuid (getField "uuid" tbV)
      rt <- realize env False tg
      check f ("realize typescript" <> either ((": " <>) . T.unpack) (const "") rt) (not (isLeft' rt))
      tsHashes <- map (fromJust . cellBlob) <$> mapM (getCellOrFail conn) [tp, tg]
      tsCompiled <- mapM doesFileExist [distFile h ext | h <- tsHashes, ext <- [".ts", ".d.ts"]]
      check f "dist has .ts/.d.ts per blob" (and tsCompiled)
      rtb <- realize env False tb
      check f "realize fails when tsc rejects the code" (isLeft' rtb)
      Right _ <- hostCall env "set_root" ["name" .= ("ts-main" :: Text), "cells" .= [tg]]
      notEntry <- hostCall env "compile_root" ["name" .= ("ts-main" :: Text)]
      check f "compile_root refuses a root whose x takes arguments" (isLeft' notEntry)
      Right tmV <-
        hostCall env "define_cell" ["name" .= ("tsMain" :: Text), "description" .= ("Greets Ada using " <> UUID.toText tg :: Text), "content_type" .= ("typescript-value" :: Text)]
      let tm = asUuid (getField "uuid" tmV)
      rtm <- realize env False tm
      check f ("realize typescript main" <> either ((": " <>) . T.unpack) (const "") rtm) (not (isLeft' rtm))
      tmh <- fromJust . cellBlob <$> getCellOrFail conn tm
      Right _ <- hostCall env "set_root" ["name" .= ("ts-main" :: Text), "cells" .= [tm]]
      ct <- hostCall env "compile_root" ["name" .= ("ts-main" :: Text)]
      check f ("compile_root typescript" <> either ((": " <>) . T.unpack) (const "") ct) (not (isLeft' ct))
      tsRoot <- listDirectory (dist </> "ts-main")
      check f "compile_root wrote .js for the modules, main.js and index.html" $
        all (`elem` tsRoot) (["main.js", "index.html"] ++ ["M_" <> T.unpack (unHash h) <> ext | h <- tmh : tsHashes, ext <- [".ts", ".js"]])
      mainJs <- T.pack <$> readFile (dist </> "ts-main" </> "main.js")
      check f "main.js imports the root module with its extension and calls x" $
        ("\"./M_" <> unHash tmh <> ".js\"") `T.isInfixOf` mainJs && ("M_" <> unHash tmh <> ".x()") `T.isInfixOf` mainJs
      html <- T.pack <$> readFile (dist </> "ts-main" </> "index.html")
      esbuild <- findExecutable "esbuild"
      let script = maybe "main.js" (const "bundle.js") esbuild
      check f ("index.html loads " <> script) (("src=\"./" <> T.pack script <> "\"") `T.isInfixOf` html)
      check f (script <> " exists") (script `elem` tsRoot)
      node <- findExecutable "node"
      case node of
        Nothing -> putStrLn "  skip running main.js (no node on PATH)"
        Just n -> do
          out <- try (readProcess n [dist </> "ts-main" </> "main.js"] "") :: IO (Either SomeException String)
          check f ("main.js runs: " <> show out) (out `seq` either (const False) (== "hi Ada\n") out)
      Right _ <- hostCall env "delete_root" ["name" .= ("ts-main" :: Text)]
      mapM_ (\u -> hostCall env "delete_cell" ["uuid" .= u]) [tb, tm, tg, tp]

  -- Re-realizing is a no-op.
  Right rs2 <- realize env False greet
  check f "already realized: no new runs" (not (any rFresh rs2))

  -- Hermetic scope: greet's session can see Person but not 'other'.
  tok <- createSession conn "test" greet
  let tools = hermeticTools conn build tok
      hcall name args = toolRun (head [t | t <- tools, toolName t == name]) (KM.fromList args)
  seeP <- hcall "get_cell" [("id", String ("M_" <> unHash ph <> ".T"))]
  check f "hermetic get_cell by M_<hash>.T" (not (isLeft' seeP))
  seePu <- hcall "lookup_cell" [("id", String (UUID.toText person))]
  check f "hermetic lookup by uuid" (not (isLeft' seePu))
  seeO <- hcall "lookup_cell" [("id", String (UUID.toText other))]
  check f "hermetic cannot see out-of-scope cell" (isLeft' seeO)
  closeSession conn "test" tok "done"
  afterClose <- hcall "get_task" []
  check f "closed session refuses" (isLeft' afterClose)
  check f "no roots tool in hermetic" (all (\t -> not ("root" `T.isInfixOf` toolName t)) tools)

  -- Roots and export.
  Right _ <- hostCall env "set_root" ["name" .= ("hs-main" :: Text), "cells" .= [greet]]
  Just root <- getRoot conn "hs-main"
  check f "root holds greet output" (rootBlobs root == [gh])
  Right ex <- hostCall env "export_root" ["name" .= ("hs-main" :: Text), "dir" .= (dir </> "out")]
  files <- listDirectory (dir </> "out")
  check f "export wrote both modules + manifest" (length files == 3)
  hs <- T.pack <$> readFile (dir </> "out" </> ("M_" <> T.unpack (unHash gh) <> ".hs"))
  check f "exported module header" (("module M_" <> unHash gh <> " where") `T.isInfixOf` hs)
  void (pure ex)

  -- Compiling a root: greet's x is not an IO action, so it cannot be main.
  notMain <- hostCall env "compile_root" ["name" .= ("hs-main" :: Text)]
  check f "compile_root refuses a root whose x is not IO" (isLeft' notMain)
  Right mainV <-
    hostCall env "define_cell" ["name" .= ("main" :: Text), "description" .= ("Greets Ada using " <> UUID.toText greet :: Text), "content_type" .= ("haskell-value" :: Text)]
  let mainCell = asUuid (getField "uuid" mainV)
  rm <- realize env False mainCell
  check f ("realize main" <> either ((": " <>) . T.unpack) (const "") rm) (not (isLeft' rm))
  Right _ <- hostCall env "set_root" ["name" .= ("hs-prog" :: Text), "cells" .= [mainCell]]
  _ <- reported
  cr <- hostCall env "compile_root" ["name" .= ("hs-prog" :: Text)]
  crRep <- reported
  check f ("compile_root reports its steps: " <> show crRep) $
    [(n, total) | (n, total, _) <- crRep] == [(n, 4) | n <- [0 .. 4]]
  check f ("compile_root" <> either ((": " <>) . T.unpack) (const "") cr) (not (isLeft' cr))
  rootFiles <- listDirectory (dist </> "hs-prog")
  check f "compile_root wrote Main.hs and did not copy the modules" $
    "Main.hs" `elem` rootFiles && not (any ((== "M_") . take 2) rootFiles)
  ran <- try (readProcess (dist </> "hs-prog" </> "hs-prog") [] "") :: IO (Either SomeException String)
  check f ("compiled executable runs: " <> show ran) (either (const False) ("hi T {name = \"Ada\", age = 36}" `T.isInfixOf`) (fmap T.pack ran))
  Right _ <- hostCall env "delete_root" ["name" .= ("hs-prog" :: Text)]
  Right _ <- hostCall env "delete_cell" ["uuid" .= mainCell]
  Right _ <- hostCall env "set_root" ["name" .= ("_beef" :: Text), "cells" .= [greet]]
  clash <- hostCall env "compile_root" ["name" .= ("_beef" :: Text)]
  check f "compile_root refuses a name starting with _" (isLeft' clash)
  Right _ <- hostCall env "delete_root" ["name" .= ("_beef" :: Text)]

  -- Updating Person unlinks Person's and greet's outputs.
  Right upd <- hostCall env "update_cell" ["uuid" .= person, "description" .= ("A person with a name." :: Text)]
  check f "update reports invalidated cells" (getField "invalidated" upd /= Array mempty)
  pc2 <- getCellOrFail conn person
  gc2 <- getCellOrFail conn greet
  oc2 <- getCellOrFail conn other
  check f "updated cell output unlinked" (isNothing (cellBlob pc2))
  check f "dependent output unlinked" (isNothing (cellBlob gc2))
  check f "unrelated cell untouched" (isNothing (cellBlob oc2))

  -- The root still pins the old blobs; gc keeps them.
  _ <- gc conn "test"
  stillThere <- blobExists conn gh
  check f "gc keeps rooted blob and its children" stillThere
  Right _ <- hostCall env "delete_root" ["name" .= ("hs-main" :: Text)]
  Right deadV <- hostCall env "gc" []
  let dead = case getField "deleted" deadV of
        Array a -> [Hash t | String t <- V.toList a]
        _ -> []
  check f "gc removes unrooted stale blobs" (gh `elem` dead && ph `elem` dead)
  gone <- not <$> doesFileExist (distFile gh ".hs")
  check f "gc removes their dist directories" gone

  -- Cycles are refused.
  cyc <- hostCall env "update_cell" ["uuid" .= person, "description" .= ("needs " <> UUID.toText greet :: Text)]
  check f "cycle rejected" (isLeft' cyc)
  self' <- hostCall env "update_cell" ["uuid" .= person, "description" .= ("me " <> UUID.toText person :: Text)]
  check f "self reference rejected" (isLeft' self')

  -- Deleting a referenced cell is refused.
  del <- hostCall env "delete_cell" ["uuid" .= person]
  check f "delete of referenced cell refused" (isLeft' del)
  delO <- hostCall env "delete_cell" ["uuid" .= other]
  check f "delete of free cell" (not (isLeft' delO))

  -- Opaque blobs with Merkle children.
  Right leafV <- hostCall env "put_blob" ["media_type" .= ("text/plain" :: Text), "text" .= ("leaf" :: Text)]
  let leaf = getField "hash" leafV
      leafH = case leaf of String t -> t; _ -> error "no hash"
  badTree <- hostCall env "put_blob" ["media_type" .= ("text/plain" :: Text), "text" .= ("no mention" :: Text), "children" .= [leaf]]
  check f "tree blob must mention child" (isLeft' badTree)
  goodTree <- hostCall env "put_blob" ["media_type" .= ("text/plain" :: Text), "text" .= ("tree: " <> leafH), "children" .= [leaf]]
  check f "tree blob accepted" (not (isLeft' goodTree))

  -- Cells as YAML, and back into another database.
  let yamlFile = dir </> "cells.yaml"
      arr k v = case getField k v of Array xs -> V.toList xs; _ -> []
  Right _ <- hostCall env "export" ["path" .= yamlFile]
  yamlText <- T.pack <$> readFile yamlFile
  cells1 <- listCells conn
  check f "export lists every cell by uuid" (all ((`T.isInfixOf` yamlText) . (<> ":") . UUID.toText . cellUuid) cells1)
  check f "export has no hashes or code" (not ("hash:" `T.isInfixOf` yamlText) && not ("data T" `T.isInfixOf` yamlText))
  conn2 <- openDB (dir </> "second.db")
  let env2 = env {envConn = conn2}
      inputs c = Map.fromList . map (\x -> (cellUuid x, (cellName x, cellDescription x, cellContentType x, cellAttributes x))) <$> listCells c
  Right imp1 <- hostCall env2 "import" ["path" .= yamlFile]
  same <- (==) <$> inputs conn <*> inputs conn2
  check f "import recreates the cells with their uuids" (same && length (arr "created" imp1) == length cells1)
  deps1 <- cellDirectRefs conn greet
  deps2 <- cellDirectRefs conn2 greet
  check f "import restores dependency edges" (deps1 == deps2 && not (null deps2))
  Right imp2 <- hostCall env2 "import" ["path" .= yamlFile]
  check f "importing again changes nothing" (null (arr "created" imp2) && null (arr "updated" imp2))
  Right impSelf <- hostCall env "import" ["path" .= yamlFile]
  check f "importing into the source changes nothing" $
    null (arr "created" impSelf) && null (arr "updated" impSelf) && null (arr "invalidated" impSelf)
  writeFile yamlFile (T.unpack (T.replace "name: Person\n" "name: PersonEdited\n" yamlText))
  Right imp3 <- hostCall env2 "import" ["path" .= yamlFile]
  edited <- fmap cellName <$> getCell conn2 person
  check f "import updates a changed cell" (arr "updated" imp3 == [String (UUID.toText person)] && edited == Just "PersonEdited")
  -- Editing a realized cell in the file, leaving its old hash there.
  let editedFile = dir </> "edited.yaml"
  Right _ <- realize env False greet
  Right _ <- hostCall env "set_root" ["name" .= ("rr" :: Text), "cells" .= [greet]]
  Just rrOld <- getRoot conn "rr"
  Right _ <- hostCall env "update_cell" ["uuid" .= person, "description" .= ("A person, renamed." :: Text)]
  greetStale <- getCellOrFail conn greet
  staleCompile <- hostCall env "compile_root" ["name" .= ("rr" :: Text)]
  check f "compile_root refuses a root whose cell is not realized" $
    either ("is not realized" `T.isInfixOf`) (const False) staleCompile
  _ <- reported
  rr <- hostCall env "realize_root" ["name" .= ("rr" :: Text)]
  rrRep <- reported
  check f ("realize_root counts each cell once: " <> show rrRep) $
    [(n, total) | (n, total, _) <- rrRep] == [(0, 2), (1, 2), (2, 2)]
  Just rrNew <- getRoot conn "rr"
  greetNow <- getCellOrFail conn greet
  check f "realize_root realizes the root's cells and repoints it" $
    not (isLeft' rr)
      && isNothing (cellBlob greetStale)
      && fmap (: []) (cellBlob greetNow) == Just (rootBlobs rrNew)
      && rootCells rrNew == [greet]
      && rootUpdatedAt rrNew > rootUpdatedAt rrOld
  noRoot <- hostCall env "realize_root" ["name" .= ("nope" :: Text)]
  check f "realize_root refuses an unknown root" (isLeft' noRoot)
  Right _ <- hostCall env "delete_root" ["name" .= ("rr" :: Text)]
  reRealized <- realize env False greet
  lockText <- TIO.readFile (dir </> "djabba.lock.yaml")
  lockCells <- listCells conn
  check f "realize writes the lock file" $
    T.lines lockText == sort [UUID.toText (cellUuid c) <> ": " <> unHash h | c <- lockCells, Just h <- [cellBlob c]]
      && not (T.null lockText)
  Right _ <- hostCall env "export" ["path" .= editedFile]
  selfText <- T.pack <$> readFile editedFile
  realizedCells <- filter (not . isNothing . cellBlob) <$> listCells conn
  staleOk <- case realizedCells of
    [] -> pure False
    rc : _ -> do
      let line = "name: " <> cellName rc <> "\n"
      length (T.unpack selfText) `seq` writeFile editedFile (T.unpack (T.replace line ("name: " <> cellName rc <> "Edited\n") selfText))
      Right impStale <- hostCall env "import" ["path" .= editedFile]
      now <- getCell conn (cellUuid rc)
      pure $
        (now >>= cellBlob) == Nothing
          && String (UUID.toText (cellUuid rc)) `elem` arr "invalidated" impStale
  check f "import of a changed realized cell unlinks its output" (either (const False) (const True) reRealized && staleOk)
  Right lockV <- hostCall env "lock" []
  lockNow <- TIO.readFile (dir </> "djabba.lock.yaml")
  lockCells2 <- listCells conn
  let lockWant = sort [UUID.toText (cellUuid c) <> ": " <> unHash h | c <- lockCells2, Just h <- [cellBlob c]]
  check f "lock rewrites the lock file from the current outputs" $
    lockNow /= lockText
      && T.lines lockNow == (if null lockWant then ["{}"] else lockWant)
      && getField "cells" lockV == Number (fromIntegral (length lockWant))
  writeFile yamlFile . unlines $
    [ "11111111-1111-4111-8111-111111111111:"
    , "  name: fine"
    , "  content_type: haskell-value"
    , "  description: Fine."
    , "22222222-2222-4222-8222-222222222222:"
    , "  name: dangling"
    , "  content_type: haskell-value"
    , "  description: Uses 33333333-3333-4333-8333-333333333333."
    ]
  bad <- hostCall env2 "import" ["path" .= yamlFile]
  n2 <- length <$> listCells conn2
  check f "import with an unknown reference changes nothing" (isLeft' bad && n2 == length cells1)
  closeDB conn2

  au <- listAudit conn Nothing
  check f "audit log records changes" (length au > 10)
  check f "audit has define" (any (("define cell " `T.isPrefixOf`) . auditText) au)
  check f "audit has unlink" (any (("unlink output of cell " `T.isPrefixOf`) . auditText) au)
  r' <- try (closeDB conn) :: IO (Either SomeException ())
  check f "close db" (not (isLeft' r'))
