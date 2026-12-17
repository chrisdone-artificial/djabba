-- | The topological graph of a cell.
module Djabba.Graph
  ( Direction (..)
  , CellGraph (..)
  , cellGraph
  , topoOrder
  ) where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Graph (SCC (..), flattenSCC, stronglyConnComp)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.UUID (UUID)
import Djabba.DB
import Djabba.Types

data Direction = Dependencies | Dependents
  deriving stock (Eq, Show)

data CellGraph = CellGraph
  { cgRoot :: UUID
  , cgDirection :: Direction
  , cgOrder :: [Cell]
  -- ^ Dependencies first (so realizing in this order works).
  , cgEdges :: [(UUID, UUID)]
  -- ^ (from, to): from depends on to.
  , cgCycles :: [[UUID]]
  }

instance ToJSON CellGraph where
  toJSON CellGraph {..} =
    object
      [ "root" .= cgRoot
      , "direction" .= case cgDirection of Dependencies -> "dependencies" :: String; Dependents -> "dependents"
      , "order"
          .= [ object
                 [ "uuid" .= cellUuid c
                 , "name" .= cellName c
                 , "content_type" .= cellContentType c
                 , "blob" .= cellBlob c
                 ]
             | c <- cgOrder
             ]
      , "edges" .= [object ["from" .= a, "to" .= b] | (a, b) <- cgEdges]
      , "cycles" .= cgCycles
      ]

-- | Build the graph with two indexed queries: a recursive CTE for the node
-- set and one lookup per node for its edges.
cellGraph :: Conn -> Direction -> UUID -> IO CellGraph
cellGraph conn dir root = do
  nodes <- case dir of
    Dependencies -> dependencyClosure conn root
    Dependents -> dependentClosure conn root
  edges <- filter (\(a, b) -> a `elem` nodes && b `elem` nodes) <$> edgesFrom conn nodes
  cells <- mapMaybe id <$> mapM (getCell conn) nodes
  let (order, cycles) = topoOrder edges nodes
      byId = Map.fromList [(cellUuid c, c) | c <- cells]
  pure
    CellGraph
      { cgRoot = root
      , cgDirection = dir
      , cgOrder = mapMaybe (`Map.lookup` byId) order
      , cgEdges = edges
      , cgCycles = cycles
      }

-- | Order nodes so that every node comes after the nodes it depends on.
-- Also returns any cycles found.
topoOrder :: [(UUID, UUID)] -> [UUID] -> ([UUID], [[UUID]])
topoOrder edges nodes =
  let succs = Map.fromListWith (++) [(a, [b]) | (a, b) <- edges]
      sccs = stronglyConnComp [(n, n, Map.findWithDefault [] n succs) | n <- nodes]
   in (concatMap flattenSCC sccs, [flattenSCC s | s@(CyclicSCC _) <- sccs])
