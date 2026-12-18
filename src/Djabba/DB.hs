-- | The SQLite store: cells, blobs, roots, audit log and hermetic sessions.
--
-- Every mutation writes a plain-text line to the @audit@ table within the
-- same transaction, so the audit log is a complete history of changes.
module Djabba.DB
  ( Conn
  , Actor
  , openDB
  , closeDB
  , withTx
  , withTxE
  , audit
  , listAudit
  -- * Cells
  , insertCell
  , updateCell
  , ImportReport (..)
  , importCells
  , deleteCell
  , getCell
  , getCellOrFail
  , listCells
  , cellDirectRefs
  , setCellOutput
  , invalidateCell
  , dependencyClosure
  , dependentClosure
  , edgesFrom
  , cellAssets
  , cellsByOutput
  -- * Blobs
  , putBlob
  , getBlob
  , blobExists
  , blobClosure
  -- * Roots
  , setRoot
  , deleteRoot
  , getRoot
  , listRoots
  , gc
  -- * Hermetic sessions
  , Session (..)
  , createSession
  , getSession
  , submitToSession
  , closeSession
  ) where

import Control.Exception (onException, throwIO)
import Control.Monad (forM, forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Aeson qualified as A
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, getCurrentTime)
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUIDv4
import Database.SQLite.Simple
import Djabba.Blob
import Djabba.Refs
import Djabba.Types

type Conn = Connection

-- | Who made a change: @host@, @cli@, @hermetic:<token>@, ...
type Actor = Text

openDB :: FilePath -> IO Conn
openDB path = do
  conn <- open path
  execute_ conn "PRAGMA busy_timeout = 10000"
  execute_ conn "PRAGMA journal_mode = WAL"
  execute_ conn "PRAGMA foreign_keys = ON"
  mapM_ (execute_ conn) schema
  pure conn

closeDB :: Conn -> IO ()
closeDB = close

schema :: [Query]
schema =
  [ "CREATE TABLE IF NOT EXISTS cells (\
    \  uuid TEXT PRIMARY KEY,\
    \  name TEXT NOT NULL,\
    \  description TEXT NOT NULL,\
    \  content_type TEXT NOT NULL,\
    \  attributes TEXT NOT NULL,\
    \  created_at TEXT NOT NULL,\
    \  updated_at TEXT NOT NULL)"
  , -- Edges of the cell graph, derived from references in description and
    -- attributes. from_uuid depends on to_uuid.
    "CREATE TABLE IF NOT EXISTS cell_refs (\
    \  from_uuid TEXT NOT NULL REFERENCES cells(uuid) ON DELETE CASCADE,\
    \  to_uuid TEXT NOT NULL REFERENCES cells(uuid),\
    \  PRIMARY KEY (from_uuid, to_uuid))"
  , "CREATE INDEX IF NOT EXISTS cell_refs_to ON cell_refs(to_uuid)"
  , "CREATE TABLE IF NOT EXISTS blobs (\
    \  hash TEXT PRIMARY KEY,\
    \  media_type TEXT NOT NULL,\
    \  content BLOB NOT NULL,\
    \  size INTEGER NOT NULL,\
    \  created_at TEXT NOT NULL)"
  , -- Merkle edges between blobs.
    "CREATE TABLE IF NOT EXISTS blob_refs (\
    \  parent_hash TEXT NOT NULL REFERENCES blobs(hash) ON DELETE CASCADE,\
    \  child_hash TEXT NOT NULL REFERENCES blobs(hash),\
    \  PRIMARY KEY (parent_hash, child_hash))"
  , "CREATE INDEX IF NOT EXISTS blob_refs_child ON blob_refs(child_hash)"
  , -- Many-to-many between cells and blobs. role = 'output' is the cell's
    -- current realization (at most one); role = 'asset' is an opaque blob the
    -- cell's description/attributes mention by hash.
    "CREATE TABLE IF NOT EXISTS cell_blobs (\
    \  cell_uuid TEXT NOT NULL REFERENCES cells(uuid) ON DELETE CASCADE,\
    \  blob_hash TEXT NOT NULL REFERENCES blobs(hash),\
    \  role TEXT NOT NULL CHECK (role IN ('output', 'asset')),\
    \  linked_at TEXT NOT NULL,\
    \  PRIMARY KEY (cell_uuid, blob_hash, role))"
  , "CREATE UNIQUE INDEX IF NOT EXISTS cell_blobs_one_output\
    \  ON cell_blobs(cell_uuid) WHERE role = 'output'"
  , "CREATE INDEX IF NOT EXISTS cell_blobs_blob ON cell_blobs(blob_hash)"
  , "CREATE TABLE IF NOT EXISTS roots (\
    \  name TEXT PRIMARY KEY,\
    \  updated_at TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS root_blobs (\
    \  root_name TEXT NOT NULL REFERENCES roots(name) ON DELETE CASCADE,\
    \  blob_hash TEXT NOT NULL REFERENCES blobs(hash),\
    \  PRIMARY KEY (root_name, blob_hash))"
  , "CREATE TABLE IF NOT EXISTS root_cells (\
    \  root_name TEXT NOT NULL REFERENCES roots(name) ON DELETE CASCADE,\
    \  cell_uuid TEXT NOT NULL REFERENCES cells(uuid),\
    \  PRIMARY KEY (root_name, cell_uuid))"
  , "CREATE TABLE IF NOT EXISTS audit (\
    \  id INTEGER PRIMARY KEY AUTOINCREMENT,\
    \  at TEXT NOT NULL,\
    \  actor TEXT NOT NULL,\
    \  text TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS hermetic_sessions (\
    \  token TEXT PRIMARY KEY,\
    \  cell_uuid TEXT NOT NULL REFERENCES cells(uuid) ON DELETE CASCADE,\
    \  created_at TEXT NOT NULL,\
    \  closed_at TEXT,\
    \  submission TEXT,\
    \  submitted_at TEXT)"
  ]

-- | Run an action in an IMMEDIATE transaction (takes the write lock up
-- front, so concurrent djabba processes serialise cleanly).
withTx :: Conn -> IO a -> IO a
withTx conn act = do
  execute_ conn "BEGIN IMMEDIATE"
  r <- act `onException` execute_ conn "ROLLBACK"
  execute_ conn "COMMIT"
  pure r

audit :: Conn -> Actor -> Text -> IO ()
audit conn actor txt = do
  now <- getCurrentTime
  execute conn "INSERT INTO audit (at, actor, text) VALUES (?, ?, ?)" (now, actor, txt)

listAudit :: Conn -> Maybe Int -> IO [AuditEntry]
listAudit conn mlimit = do
  rows <- case mlimit of
    Nothing -> query_ conn "SELECT id, at, actor, text FROM audit ORDER BY id"
    Just n ->
      reverse
        <$> query conn "SELECT id, at, actor, text FROM audit ORDER BY id DESC LIMIT ?" (Only n)
  pure [AuditEntry i at a t | (i, at, a, t) <- rows]

--------------------------------------------------------------------------------
-- Cells

u2t :: UUID -> Text
u2t = UUID.toText

t2u :: Text -> UUID
t2u t = fromMaybe (error ("djabba: corrupt uuid in database: " <> T.unpack t)) (UUID.fromText t)

encodeAttrs :: Map Text Text -> Text
encodeAttrs = TE.decodeUtf8 . BL.toStrict . A.encode

decodeAttrs :: Text -> Map Text Text
decodeAttrs = fromMaybe Map.empty . A.decodeStrict . TE.encodeUtf8

-- | All text of a cell that may contain references.
cellRefSegs :: ContentType -> Text -> Map Text Text -> [Seg]
cellRefSegs ct desc attrs =
  concatMap (scanRefs [langPrefix (contentTypeLang ct)]) (desc : Map.elems attrs)

-- | Validate and store the edges/asset links implied by a cell's text.
-- Errors (as 'Left') if a referenced UUID or hash does not exist, or the
-- cell refers to itself.
syncRefs :: Conn -> UUID -> CellInput -> IO (Either Text ([UUID], [Hash]))
syncRefs conn uuid CellInput {..} = do
  let segs = cellRefSegs ciContentType ciDescription ciAttributes
      uuids = refUuids segs
      hashes = refHashes segs
  missingU <- fmap catMaybes . forM uuids $ \u -> do
    ok <- cellExists conn u
    pure (if ok || u == uuid then Nothing else Just (UUID.toText u))
  missingH <- fmap catMaybes . forM hashes $ \h -> do
    ok <- blobExists conn h
    pure (if ok then Nothing else Just (unHash h))
  if
    | uuid `elem` uuids -> pure (Left "a cell cannot reference itself")
    | not (null missingU) -> pure (Left ("unknown cell(s) referenced: " <> T.intercalate ", " missingU))
    | not (null missingH) -> pure (Left ("unknown blob(s) referenced: " <> T.intercalate ", " missingH))
    | otherwise -> do
        execute conn "DELETE FROM cell_refs WHERE from_uuid = ?" (Only (u2t uuid))
        forM_ uuids $ \u ->
          execute conn "INSERT INTO cell_refs (from_uuid, to_uuid) VALUES (?, ?)" (u2t uuid, u2t u)
        execute conn "DELETE FROM cell_blobs WHERE cell_uuid = ? AND role = 'asset'" (Only (u2t uuid))
        now <- getCurrentTime
        forM_ hashes $ \h ->
          execute
            conn
            "INSERT INTO cell_blobs (cell_uuid, blob_hash, role, linked_at) VALUES (?, ?, 'asset', ?)"
            (u2t uuid, unHash h, now)
        -- Adding edges may have created a cycle: is this cell reachable
        -- from any of its dependencies?
        cyclic <- or <$> mapM (fmap (uuid `elem`) . dependencyClosure conn) uuids
        if cyclic
          then pure (Left "this change would create a dependency cycle")
          else pure (Right (uuids, hashes))

cellExists :: Conn -> UUID -> IO Bool
cellExists conn u =
  not . null <$> (query conn "SELECT 1 FROM cells WHERE uuid = ?" (Only (u2t u)) :: IO [Only Int])

describeInput :: CellInput -> Text
describeInput CellInput {..} =
  T.unlines
    [ "  name: " <> ciName
    , "  content_type: " <> contentTypeText ciContentType
    , "  description: " <> indentCont ciDescription
    , "  attributes: " <> encodeAttrs ciAttributes
    ]
  where
    indentCont = T.intercalate "\n    " . T.lines

insertCell :: Conn -> Actor -> CellInput -> IO (Either Text UUID)
insertCell conn actor ci@CellInput {..} = do
  uuid <- UUIDv4.nextRandom
  now <- getCurrentTime
  withTxE conn $ do
    execute
      conn
      "INSERT INTO cells (uuid, name, description, content_type, attributes, created_at, updated_at)\
      \ VALUES (?, ?, ?, ?, ?, ?, ?)"
      (u2t uuid, ciName, ciDescription, contentTypeText ciContentType, encodeAttrs ciAttributes, now, now)
    syncRefs conn uuid ci >>= \case
      Left e -> pure (Left e)
      Right (deps, assets) -> do
        audit conn actor $
          "define cell "
            <> u2t uuid
            <> "\n"
            <> describeInput ci
            <> refSummary deps assets
        pure (Right uuid)

refSummary :: [UUID] -> [Hash] -> Text
refSummary deps assets =
  "  depends on: "
    <> T.intercalate ", " (map u2t deps)
    <> "\n  assets: "
    <> T.intercalate ", " (map unHash assets)

-- | A transaction that rolls back if the action returns 'Left'.
withTxE :: Conn -> IO (Either e a) -> IO (Either e a)
withTxE conn act = do
  execute_ conn "BEGIN IMMEDIATE"
  r <- act `onException` execute_ conn "ROLLBACK"
  case r of
    Left _ -> execute_ conn "ROLLBACK"
    Right _ -> execute_ conn "COMMIT"
  pure r

-- | Replace a cell's metadata. Clears the realization of the cell and,
-- transitively, of every cell that depends on it (their generated code
-- names the old hash). Returns the invalidated cells.
updateCell :: Conn -> Actor -> UUID -> CellInput -> IO (Either Text [UUID])
updateCell conn actor uuid ci@CellInput {..} = withTxE conn $ do
  getCell conn uuid >>= \case
    Nothing -> pure (Left ("no such cell: " <> u2t uuid))
    Just old -> do
      now <- getCurrentTime
      execute
        conn
        "UPDATE cells SET name = ?, description = ?, content_type = ?, attributes = ?, updated_at = ?\
        \ WHERE uuid = ?"
        (ciName, ciDescription, contentTypeText ciContentType, encodeAttrs ciAttributes, now, u2t uuid)
      syncRefs conn uuid ci >>= \case
        Left e -> pure (Left e)
        Right (deps, assets) -> do
          audit conn actor $
            "update cell "
              <> u2t uuid
              <> "\n"
              <> "  was:\n"
              <> T.unlines (map ("  " <>) (T.lines (describeInput (toInput old))))
              <> "  now:\n"
              <> T.unlines (map ("  " <>) (T.lines (describeInput ci)))
              <> refSummary deps assets
          Right <$> invalidateCell conn actor uuid
  where
    toInput c = CellInput (cellName c) (cellDescription c) (cellContentType c) (cellAttributes c)

-- | What 'importCells' did.
data ImportReport = ImportReport
  { importCreated :: [UUID]
  , importUpdated :: [UUID]
  , importUnchanged :: [UUID]
  , importInvalidated :: [UUID]
  -- ^ Cells that lost their output: the updated ones and their dependents.
  , importRoots :: [Text]
  -- ^ Roots that were created or given different cells.
  }

-- | Create or update cells by UUID, all in one transaction. Cells that are
-- not listed are left alone. The cells may refer to each other in any
-- order. An updated cell loses its output, as do its dependents, like
-- 'updateCell'. Outputs are never set here: realize the cells.
--
-- The listed roots are made to record exactly the given cells. A root's
-- blobs are not touched (a new root holds none), so a root whose cells
-- changed, or are unrealized, is out of date until it is realized.
-- Roots that are not listed are left alone.
importCells :: Conn -> Actor -> [(UUID, CellInput)] -> [(Text, [UUID])] -> IO (Either Text ImportReport)
importCells conn actor items roots = withTxE conn . runExceptT $ do
  now <- lift getCurrentTime
  olds <- lift (forM items (\(u, _) -> getCell conn u))
  let classed = zip items olds
      created = [(u, ci) | ((u, ci), Nothing) <- classed]
      updated = [(u, ci, old) | ((u, ci), Just old) <- classed, toInput old /= ci]
      unchanged = [u | ((u, ci), Just old) <- classed, toInput old == ci]
  -- All the rows first, so that references between the cells resolve.
  lift . forM_ created $ \(u, CellInput {..}) ->
    execute
      conn
      "INSERT INTO cells (uuid, name, description, content_type, attributes, created_at, updated_at)\
      \ VALUES (?, ?, ?, ?, ?, ?, ?)"
      (u2t u, ciName, ciDescription, contentTypeText ciContentType, encodeAttrs ciAttributes, now, now)
  lift . forM_ updated $ \(u, CellInput {..}, _) ->
    execute
      conn
      "UPDATE cells SET name = ?, description = ?, content_type = ?, attributes = ?, updated_at = ?\
      \ WHERE uuid = ?"
      (ciName, ciDescription, contentTypeText ciContentType, encodeAttrs ciAttributes, now, u2t u)
  let refs u ci = ExceptT (either (\e -> Left ("cell " <> u2t u <> ": " <> e)) Right <$> syncRefs conn u ci)
  forM_ created $ \(u, ci) -> do
    (deps, assets) <- refs u ci
    lift . audit conn actor $ "define cell " <> u2t u <> "\n" <> describeInput ci <> refSummary deps assets
  forM_ updated $ \(u, ci, old) -> do
    (deps, assets) <- refs u ci
    lift . audit conn actor $
      "update cell "
        <> u2t u
        <> "\n  was:\n"
        <> T.unlines (map ("  " <>) (T.lines (describeInput (toInput old))))
        <> "  now:\n"
        <> T.unlines (map ("  " <>) (T.lines (describeInput ci)))
        <> refSummary deps assets
  invalidated <- lift (concat <$> forM updated (\(u, _, _) -> invalidateCell conn actor u))
  rootsSet <- fmap catMaybes . forM roots $ \(name, cells0) -> do
    let cells = Map.keys (Map.fromList [(c, ()) | c <- cells0])
    when (T.null (T.strip name)) (throwE "root name must not be empty")
    forM_ cells $ \u ->
      lift (getCell conn u) >>= \case
        Nothing -> throwE ("root " <> name <> ": no such cell: " <> u2t u)
        Just _ -> pure ()
    old <- lift (getRoot conn name)
    if fmap rootCells old == Just cells
      then pure Nothing
      else lift $ do
        when (isNothing old) $
          execute conn "INSERT INTO roots (name, updated_at) VALUES (?, ?)" (name, now)
        execute conn "UPDATE roots SET updated_at = ? WHERE name = ?" (now, name)
        execute conn "DELETE FROM root_cells WHERE root_name = ?" (Only name)
        forM_ cells $ \u ->
          execute conn "INSERT INTO root_cells (root_name, cell_uuid) VALUES (?, ?)" (name, u2t u)
        audit conn actor ("set cells of root " <> name <> "\n  cells: " <> T.intercalate ", " (map u2t cells))
        pure (Just name)
  pure
    ImportReport
      { importCreated = map fst created
      , importUpdated = [u | (u, _, _) <- updated]
      , importUnchanged = unchanged
      , importInvalidated = nub invalidated
      , importRoots = rootsSet
      }
  where
    toInput c = CellInput (cellName c) (cellDescription c) (cellContentType c) (cellAttributes c)

-- | Remove the output link of a cell and all its transitive dependents.
invalidateCell :: Conn -> Actor -> UUID -> IO [UUID]
invalidateCell conn actor uuid = do
  affected <- dependentClosure conn uuid
  forM affected $ \u -> do
    rows <-
      query conn "SELECT blob_hash FROM cell_blobs WHERE cell_uuid = ? AND role = 'output'" (Only (u2t u))
    forM_ rows $ \(Only h) -> do
      execute conn "DELETE FROM cell_blobs WHERE cell_uuid = ? AND role = 'output'" (Only (u2t u))
      audit conn actor $
        "unlink output of cell "
          <> u2t u
          <> " (was blob "
          <> (h :: Text)
          <> ")"
          <> (if u == uuid then "" else " because dependency " <> u2t uuid <> " changed")
    pure u

deleteCell :: Conn -> Actor -> UUID -> IO (Either Text ())
deleteCell conn actor uuid = withTxE conn $ do
  getCell conn uuid >>= \case
    Nothing -> pure (Left ("no such cell: " <> u2t uuid))
    Just c -> do
      dependents <- query conn "SELECT from_uuid FROM cell_refs WHERE to_uuid = ?" (Only (u2t uuid))
      roots <- query conn "SELECT root_name FROM root_cells WHERE cell_uuid = ?" (Only (u2t uuid))
      if
        | not (null dependents) ->
            pure (Left ("cell is referenced by: " <> T.intercalate ", " (map fromOnly dependents)))
        | not (null roots) ->
            pure (Left ("cell is held by root(s): " <> T.intercalate ", " (map fromOnly roots)))
        | otherwise -> do
            execute conn "DELETE FROM cells WHERE uuid = ?" (Only (u2t uuid))
            audit conn actor ("delete cell " <> u2t uuid <> " (" <> cellName c <> ")")
            pure (Right ())

type CellRow = (Text, Text, Text, Text, Text, UTCTime, UTCTime, Maybe Text)

cellSelect :: Query
cellSelect =
  "SELECT c.uuid, c.name, c.description, c.content_type, c.attributes, c.created_at, c.updated_at,\
  \ (SELECT blob_hash FROM cell_blobs b WHERE b.cell_uuid = c.uuid AND b.role = 'output')\
  \ FROM cells c"

rowToCell :: CellRow -> Cell
rowToCell (u, n, d, ct, attrs, cr, up, b) =
  Cell
    { cellUuid = t2u u
    , cellName = n
    , cellDescription = d
    , cellContentType = either (error . T.unpack) id (parseContentType ct)
    , cellAttributes = decodeAttrs attrs
    , cellBlob = Hash <$> b
    , cellCreatedAt = cr
    , cellUpdatedAt = up
    }

getCell :: Conn -> UUID -> IO (Maybe Cell)
getCell conn uuid = do
  rows <- query conn (cellSelect <> " WHERE c.uuid = ?") (Only (u2t uuid))
  pure (case rows of r : _ -> Just (rowToCell r); [] -> Nothing)

getCellOrFail :: Conn -> UUID -> IO Cell
getCellOrFail conn uuid =
  getCell conn uuid >>= maybe (throwIO (userError ("no such cell: " <> show uuid))) pure

listCells :: Conn -> IO [Cell]
listCells conn = map rowToCell <$> query_ conn (cellSelect <> " ORDER BY c.created_at")

cellDirectRefs :: Conn -> UUID -> IO [UUID]
cellDirectRefs conn uuid =
  map (t2u . fromOnly)
    <$> query conn "SELECT to_uuid FROM cell_refs WHERE from_uuid = ? ORDER BY to_uuid" (Only (u2t uuid))

cellAssets :: Conn -> UUID -> IO [Hash]
cellAssets conn uuid =
  map (Hash . fromOnly)
    <$> query
      conn
      "SELECT blob_hash FROM cell_blobs WHERE cell_uuid = ? AND role = 'asset' ORDER BY blob_hash"
      (Only (u2t uuid))

-- | Cells whose current output is the given blob.
cellsByOutput :: Conn -> Hash -> IO [UUID]
cellsByOutput conn (Hash h) =
  map (t2u . fromOnly)
    <$> query conn "SELECT cell_uuid FROM cell_blobs WHERE blob_hash = ? AND role = 'output'" (Only h)

-- | Record a realization: link the cell to its output blob.
setCellOutput :: Conn -> Actor -> UUID -> Hash -> IO ()
setCellOutput conn actor uuid (Hash h) = do
  now <- getCurrentTime
  execute conn "DELETE FROM cell_blobs WHERE cell_uuid = ? AND role = 'output'" (Only (u2t uuid))
  execute
    conn
    "INSERT INTO cell_blobs (cell_uuid, blob_hash, role, linked_at) VALUES (?, ?, 'output', ?)"
    (u2t uuid, h, now)
  audit conn actor ("link output of cell " <> u2t uuid <> " -> blob " <> h)

-- | The cell and everything it transitively depends on (recursive CTE;
-- terminates on cycles because UNION de-duplicates).
dependencyClosure :: Conn -> UUID -> IO [UUID]
dependencyClosure conn uuid =
  map (t2u . fromOnly)
    <$> query
      conn
      "WITH RECURSIVE closure(uuid) AS (\
      \  SELECT ? UNION\
      \  SELECT r.to_uuid FROM cell_refs r JOIN closure c ON r.from_uuid = c.uuid)\
      \ SELECT uuid FROM closure"
      (Only (u2t uuid))

-- | The cell and everything that transitively depends on it.
dependentClosure :: Conn -> UUID -> IO [UUID]
dependentClosure conn uuid =
  map (t2u . fromOnly)
    <$> query
      conn
      "WITH RECURSIVE closure(uuid) AS (\
      \  SELECT ? UNION\
      \  SELECT r.from_uuid FROM cell_refs r JOIN closure c ON r.to_uuid = c.uuid)\
      \ SELECT uuid FROM closure"
      (Only (u2t uuid))

-- | All dependency edges (from, to) whose source is in the given set.
edgesFrom :: Conn -> [UUID] -> IO [(UUID, UUID)]
edgesFrom conn us = do
  rows <- forM us $ \u ->
    query conn "SELECT from_uuid, to_uuid FROM cell_refs WHERE from_uuid = ?" (Only (u2t u))
  pure [(t2u a, t2u b) | (a, b) <- concat rows]

--------------------------------------------------------------------------------
-- Blobs

-- | Store a blob (idempotent). Children must already exist and must be
-- mentioned in the content.
putBlob :: Conn -> Actor -> Text -> ByteString -> [Hash] -> IO (Either Text Hash)
putBlob conn actor mediaType content children = do
  let h@(Hash ht) = hashBytes content
      missing = missingChildren content children
  absent <- filter snd <$> forM children (\c -> (c,) . not <$> blobExists conn c)
  if
    | not (null missing) ->
        pure (Left ("child hash(es) not mentioned in content: " <> T.intercalate ", " (map unHash missing)))
    | not (null absent) ->
        pure (Left ("unknown child blob(s): " <> T.intercalate ", " (map (unHash . fst) absent)))
    | otherwise -> do
        exists <- blobExists conn h
        unless exists $ do
          now <- getCurrentTime
          execute
            conn
            "INSERT INTO blobs (hash, media_type, content, size, created_at) VALUES (?, ?, ?, ?, ?)"
            (ht, mediaType, content, BS.length content, now)
          forM_ (sort children) $ \(Hash c) ->
            execute conn "INSERT OR IGNORE INTO blob_refs (parent_hash, child_hash) VALUES (?, ?)" (ht, c)
          audit conn actor $
            "put blob "
              <> ht
              <> " ("
              <> mediaType
              <> ", "
              <> T.pack (show (BS.length content))
              <> " bytes, children: "
              <> T.intercalate ", " (map unHash children)
              <> ")"
              <> ( if "text/" `T.isPrefixOf` mediaType
                     then "\n" <> T.unlines (map ("  | " <>) (T.lines (TE.decodeUtf8Lenient content)))
                     else ""
                 )
        pure (Right h)

getBlob :: Conn -> Hash -> IO (Maybe Blob)
getBlob conn (Hash h) = do
  rows <- query conn "SELECT media_type, content, size, created_at FROM blobs WHERE hash = ?" (Only h)
  case rows of
    [] -> pure Nothing
    (mt, content, size, cr) : _ -> do
      kids <- query conn "SELECT child_hash FROM blob_refs WHERE parent_hash = ? ORDER BY child_hash" (Only h)
      pure (Just (Blob (Hash h) mt content size (map (Hash . fromOnly) kids) cr))

blobExists :: Conn -> Hash -> IO Bool
blobExists conn (Hash h) =
  not . null <$> (query conn "SELECT 1 FROM blobs WHERE hash = ?" (Only h) :: IO [Only Int])

-- | The given blobs and all their Merkle descendants.
blobClosure :: Conn -> [Hash] -> IO [Hash]
blobClosure conn roots = go Map.empty roots
  where
    go seen [] = pure (Map.keys seen)
    go seen (h : rest)
      | Map.member h seen = go seen rest
      | otherwise = do
          kids <- query conn "SELECT child_hash FROM blob_refs WHERE parent_hash = ?" (Only (unHash h))
          go (Map.insert h () seen) (map (Hash . fromOnly) kids ++ rest)

--------------------------------------------------------------------------------
-- Roots

-- | Create or replace a root. The root holds the given blobs plus the
-- current outputs of the given cells (which must all be realized).
setRoot :: Conn -> Actor -> Text -> [UUID] -> [Hash] -> IO (Either Text Root)
setRoot conn actor name cells blobs = withTxE conn $ do
  cellOuts <- forM cells $ \u -> do
    mc <- getCell conn u
    pure $ case mc of
      Nothing -> Left ("no such cell: " <> u2t u)
      Just c -> maybe (Left ("cell " <> u2t u <> " is not realized; realize it first")) Right (cellBlob c)
  missing <- filter (not . snd) <$> forM blobs (\b -> (b,) <$> blobExists conn b)
  case sequence cellOuts of
    Left e -> pure (Left e)
    Right outs
      | T.null (T.strip name) -> pure (Left "root name must not be empty")
      | not (null missing) ->
          pure (Left ("unknown blob(s): " <> T.intercalate ", " (map (unHash . fst) missing)))
      | null (blobs ++ outs) -> pure (Left "a root must hold at least one blob")
      | otherwise -> do
          now <- getCurrentTime
          let allBlobs = Map.keys (Map.fromList [(b, ()) | b <- blobs ++ outs])
          execute conn "DELETE FROM roots WHERE name = ?" (Only name)
          execute conn "INSERT INTO roots (name, updated_at) VALUES (?, ?)" (name, now)
          forM_ allBlobs $ \(Hash b) ->
            execute conn "INSERT INTO root_blobs (root_name, blob_hash) VALUES (?, ?)" (name, b)
          forM_ cells $ \u ->
            execute conn "INSERT OR IGNORE INTO root_cells (root_name, cell_uuid) VALUES (?, ?)" (name, u2t u)
          audit conn actor $
            "set root "
              <> name
              <> "\n  blobs: "
              <> T.intercalate ", " (map unHash allBlobs)
              <> "\n  cells: "
              <> T.intercalate ", " (map u2t cells)
          pure (Right (Root name allBlobs cells now))

deleteRoot :: Conn -> Actor -> Text -> IO (Either Text ())
deleteRoot conn actor name = withTxE conn $ do
  getRoot conn name >>= \case
    Nothing -> pure (Left ("no such root: " <> name))
    Just _ -> do
      execute conn "DELETE FROM roots WHERE name = ?" (Only name)
      audit conn actor ("delete root " <> name)
      pure (Right ())

getRoot :: Conn -> Text -> IO (Maybe Root)
getRoot conn name = do
  rows <- query conn "SELECT updated_at FROM roots WHERE name = ?" (Only name)
  case rows of
    [] -> pure Nothing
    Only up : _ -> do
      bs <- query conn "SELECT blob_hash FROM root_blobs WHERE root_name = ? ORDER BY blob_hash" (Only name)
      cs <- query conn "SELECT cell_uuid FROM root_cells WHERE root_name = ? ORDER BY cell_uuid" (Only name)
      pure (Just (Root name (map (Hash . fromOnly) bs) (map (t2u . fromOnly) cs) up))

listRoots :: Conn -> IO [Root]
listRoots conn = do
  names <- query_ conn "SELECT name FROM roots ORDER BY name"
  catMaybes <$> mapM (getRoot conn . fromOnly) names

-- | Delete every blob not reachable from a root, a cell output/asset link,
-- or an open hermetic session. Returns the deleted hashes.
gc :: Conn -> Actor -> IO [Hash]
gc conn actor = withTx conn $ do
  live <-
    map (Hash . fromOnly)
      <$> query_
        conn
        "SELECT blob_hash FROM root_blobs UNION SELECT blob_hash FROM cell_blobs"
  keep <- Map.fromList . map (,()) <$> blobClosure conn live
  all' <- map (Hash . fromOnly) <$> query_ conn "SELECT hash FROM blobs"
  let dead = filter (`Map.notMember` keep) all'
  -- Delete parents before children so blob_refs FKs stay satisfied.
  forM_ dead $ \(Hash h) -> execute conn "DELETE FROM blob_refs WHERE parent_hash = ?" (Only h)
  forM_ dead $ \(Hash h) -> execute conn "DELETE FROM blobs WHERE hash = ?" (Only h)
  unless (null dead) $
    audit conn actor ("gc deleted blobs: " <> T.intercalate ", " (map unHash dead))
  pure dead

--------------------------------------------------------------------------------
-- Hermetic sessions

data Session = Session
  { sessToken :: Text
  , sessCell :: UUID
  , sessClosed :: Bool
  , sessSubmission :: Maybe Text
  }
  deriving stock (Show)

createSession :: Conn -> Actor -> UUID -> IO Text
createSession conn actor cell = do
  token <- UUID.toText <$> UUIDv4.nextRandom
  now <- getCurrentTime
  withTx conn $ do
    execute
      conn
      "INSERT INTO hermetic_sessions (token, cell_uuid, created_at) VALUES (?, ?, ?)"
      (token, u2t cell, now)
    audit conn actor ("open hermetic session " <> token <> " for cell " <> u2t cell)
  pure token

getSession :: Conn -> Text -> IO (Maybe Session)
getSession conn token = do
  rows <-
    query
      conn
      "SELECT cell_uuid, closed_at IS NOT NULL, submission FROM hermetic_sessions WHERE token = ?"
      (Only token)
  pure $ case rows of
    (c, closed, sub) : _ -> Just (Session token (t2u c) closed sub)
    [] -> Nothing

submitToSession :: Conn -> Actor -> Text -> Text -> IO ()
submitToSession conn actor token source = withTx conn $ do
  now <- getCurrentTime
  execute
    conn
    "UPDATE hermetic_sessions SET submission = ?, submitted_at = ? WHERE token = ? AND closed_at IS NULL"
    (source, now, token)
  audit conn actor $
    "hermetic session " <> token <> " submitted:\n" <> T.unlines (map ("  | " <>) (T.lines source))

closeSession :: Conn -> Actor -> Text -> Text -> IO ()
closeSession conn actor token outcome = withTx conn $ do
  now <- getCurrentTime
  execute conn "UPDATE hermetic_sessions SET closed_at = ? WHERE token = ?" (now, token)
  audit conn actor ("close hermetic session " <> token <> ": " <> outcome)
