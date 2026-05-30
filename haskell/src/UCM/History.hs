{-# LANGUAGE OverloadedStrings #-}

module UCM.History
  ( DependencyGraph(..)
  , NodeInfo(..)
  , EdgeInfo(..)
  , buildDependencyGraph
  , buildDependencyGraphBounded
  , generateDOT
  , generateDOTIncremental
  , traverseDependencies
  , traverseDependenciesBounded
  , traverseDependents
  , traverseDependentsBounded
  , findAllRelated
  , printHistory
  , generateDependencyDOT
  , generateDependencyDOTBounded
  ) where

import UCM.AST
import UCM.Storage
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Builder as TB
import Data.Set (Set)
import qualified Data.Set as S
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (fromMaybe, mapMaybe)
import Control.Monad (foldM)
import Control.Monad.State.Strict (StateT, evalStateT, get, put, modify', lift)

data NodeType
  = NodeCommit
  | NodeModule
  | NodeFunction
  | NodeExpression
  deriving (Eq, Ord, Show)

data NodeInfo = NodeInfo
  { niHash :: Hash
  , niType :: NodeType
  , niLabel :: Text
  } deriving (Eq, Ord, Show)

data EdgeInfo = EdgeInfo
  { eiFrom :: Hash
  , eiTo :: Hash
  , eiLabel :: Maybe Text
  } deriving (Eq, Ord, Show)

data DependencyGraph = DependencyGraph
  { dgNodes :: Map Hash NodeInfo
  , dgEdges :: Set EdgeInfo
  } deriving (Eq, Show)

emptyGraph :: DependencyGraph
emptyGraph = DependencyGraph M.empty S.empty

mergeGraphs :: DependencyGraph -> DependencyGraph -> DependencyGraph
mergeGraphs g1 g2 = DependencyGraph
  { dgNodes = M.union (dgNodes g1) (dgNodes g2)
  , dgEdges = S.union (dgEdges g1) (dgEdges g2)
  }

nodeTypeToColor :: NodeType -> Text
nodeTypeToColor NodeCommit = "#FF6B6B"
nodeTypeToColor NodeModule = "#4ECDC4"
nodeTypeToColor NodeFunction = "#45B7D1"
nodeTypeToColor NodeExpression = "#96CEB4"

nodeTypeToShape :: NodeType -> Text
nodeTypeToShape NodeCommit = "box"
nodeTypeToShape NodeModule = "ellipse"
nodeTypeToShape NodeFunction = "diamond"
nodeTypeToShape NodeExpression = "note"

shortHash :: Hash -> Text
shortHash (Hash h) = T.take 12 h

escapeText :: Text -> Text
escapeText = T.replace "\"" "\\\""

data TraversalState = TraversalState
  { tsVisited :: Set Hash
  , tsNodeCount :: Int
  , tsDepth :: Int
  }

buildDependencyGraph
  :: FilePath
  -> Hash
  -> Bool
  -> Bool
  -> IO DependencyGraph
buildDependencyGraph path startHash includeDeps includeReds = do
  buildDependencyGraphBounded path startHash includeDeps includeReds maxBound maxBound

buildDependencyGraphBounded
  :: FilePath
  -> Hash
  -> Bool
  -> Bool
  -> Int
  -> Int
  -> IO DependencyGraph
buildDependencyGraphBounded path startHash includeDeps includeReds maxDep maxN = do
  mCommit <- getCommit path startHash
  mModule <- if isJust mCommit
               then return Nothing
               else getModule path startHash
  mFunction <- if isJust mModule
                 then return Nothing
                 else getFunction path startHash

  let rootType = determineNodeType mCommit mModule mFunction
      rootLabel = determineNodeLabel mCommit mModule mFunction startHash
      rootNode = NodeInfo startHash rootType rootLabel
      initialGraph = emptyGraph { dgNodes = M.singleton startHash rootNode }
      initialState = TraversalState { tsVisited = S.singleton startHash, tsNodeCount = 1, tsDepth = 0 }

  depGraph <- if includeDeps
                then evalStateT (traverseDependenciesBounded path startHash initialGraph) (initialState { tsDepth = 0 })
                else return initialGraph
  let afterDepsState = TraversalState (tsVisited initialState) (tsNodeCount initialState + M.size (dgNodes depGraph) - 1) 0
  fullGraph <- if includeReds
                 then evalStateT (traverseDependentsBounded path startHash depGraph) afterDepsState
                 else return depGraph

  return fullGraph
  where
    maxDepth = maxDep
    maxNodes = maxN
    isJust (Just _) = True
    isJust _ = False

determineNodeType :: Maybe Commit -> Maybe Module -> Maybe FunctionDef -> NodeType
determineNodeType (Just _) _ _ = NodeCommit
determineNodeType _ (Just _) _ = NodeModule
determineNodeType _ _ (Just _) = NodeFunction
determineNodeType _ _ _ = NodeExpression

determineNodeLabel :: Maybe Commit -> Maybe Module -> Maybe FunctionDef -> Hash -> Text
determineNodeLabel (Just c) _ _ _ = "Commit: " <> shortHash (commitHash c)
determineNodeLabel _ (Just m) _ _ = "Module: " <> modName m
determineNodeLabel _ _ (Just f) _ = "Function: " <> funcName f
determineNodeLabel _ _ _ h = "Expr: " <> shortHash h

lookupNodeInfo :: FilePath -> Hash -> IO NodeInfo
lookupNodeInfo path h = do
  mCommit <- getCommit path h
  mModule <- if isJust mCommit then return Nothing else getModule path h
  mFunction <- if isJust mModule then return Nothing else getFunction path h
  return $ NodeInfo h (determineNodeType mCommit mModule mFunction) (determineNodeLabel mCommit mModule mFunction h)
  where
    isJust (Just _) = True
    isJust _ = False

traverseDependencies
  :: FilePath
  -> Hash
  -> Set Hash
  -> DependencyGraph
  -> IO DependencyGraph
traverseDependencies path current visited graph =
  if S.member current visited
    then return graph
    else do
      let visited' = S.insert current visited
      deps <- getDependencies path current
      foldM (processDep visited') graph deps
  where
    processDep visited' g depHash = do
      nodeInfo <- lookupNodeInfo path depHash
      let edgeInfo = EdgeInfo current depHash (Just "depends")
          newGraph = g
            { dgNodes = M.insert depHash nodeInfo (dgNodes g)
            , dgEdges = S.insert edgeInfo (dgEdges g)
            }
      traverseDependencies path depHash visited' newGraph

traverseDependenciesBounded
  :: FilePath
  -> Hash
  -> DependencyGraph
  -> StateT TraversalState IO DependencyGraph
traverseDependenciesBounded path current graph = do
  st <- get
  if tsNodeCount st >= maxNodes || tsDepth st >= maxDepth
    then return graph
    else do
      deps <- lift $ getDependencies path current
      foldM (processDep) graph deps
  where
    maxDepth = 10
    maxNodes = 10000
    processDep g depHash = do
      st <- get
      if S.member depHash (tsVisited st)
        then return g
        else do
          if tsNodeCount st >= maxNodes
            then return g
            else do
              nodeInfo <- lift $ lookupNodeInfo path depHash
              let edgeInfo = EdgeInfo current depHash (Just "depends")
                  newGraph = g
                    { dgNodes = M.insert depHash nodeInfo (dgNodes g)
                    , dgEdges = S.insert edgeInfo (dgEdges g)
                    }
              modify' $ \s -> s { tsVisited = S.insert depHash (tsVisited s)
                                , tsNodeCount = tsNodeCount s + 1
                                , tsDepth = tsDepth s + 1
                                }
              result <- traverseDependenciesBounded path depHash newGraph
              modify' $ \s -> s { tsDepth = tsDepth s - 1 }
              return result

traverseDependents
  :: FilePath
  -> Hash
  -> Set Hash
  -> DependencyGraph
  -> IO DependencyGraph
traverseDependents path current visited graph =
  if S.member current visited
    then return graph
    else do
      let visited' = S.insert current visited
      deps <- getDependents path current
      foldM (processDep visited') graph deps
  where
    processDep visited' g depHash = do
      nodeInfo <- lookupNodeInfo path depHash
      let edgeInfo = EdgeInfo depHash current (Just "depends")
          newGraph = g
            { dgNodes = M.insert depHash nodeInfo (dgNodes g)
            , dgEdges = S.insert edgeInfo (dgEdges g)
            }
      traverseDependents path depHash visited' newGraph

traverseDependentsBounded
  :: FilePath
  -> Hash
  -> DependencyGraph
  -> StateT TraversalState IO DependencyGraph
traverseDependentsBounded path current graph = do
  st <- get
  if tsNodeCount st >= maxNodes || tsDepth st >= maxDepth
    then return graph
    else do
      deps <- lift $ getDependents path current
      foldM processDep graph deps
  where
    maxDepth = 10
    maxNodes = 10000
    processDep g depHash = do
      st <- get
      if S.member depHash (tsVisited st)
        then return g
        else do
          if tsNodeCount st >= maxNodes
            then return g
            else do
              nodeInfo <- lift $ lookupNodeInfo path depHash
              let edgeInfo = EdgeInfo depHash current (Just "depends")
                  newGraph = g
                    { dgNodes = M.insert depHash nodeInfo (dgNodes g)
                    , dgEdges = S.insert edgeInfo (dgEdges g)
                    }
              modify' $ \s -> s { tsVisited = S.insert depHash (tsVisited s)
                                , tsNodeCount = tsNodeCount s + 1
                                , tsDepth = tsDepth s + 1
                                }
              result <- traverseDependentsBounded path depHash newGraph
              modify' $ \s -> s { tsDepth = tsDepth s - 1 }
              return result

findAllRelated :: FilePath -> Hash -> IO (Set Hash)
findAllRelated path startHash = do
  (_, visited) <- go startHash S.empty
  return visited
  where
    go current visited =
      if S.member current visited
        then return (S.empty, visited)
        else do
          let visited' = S.insert current visited
          deps <- getDependencies path current
          reds <- getDependents path current
          (depsNodes, visited'') <- foldM collect (S.empty, visited') deps
          (redsNodes, visited''') <- foldM collect (depsNodes, visited'') reds
          return (S.insert current (S.union depsNodes redsNodes), visited''')
    collect (acc, v) h = do
      (nodes, v') <- go h v
      return (S.union acc nodes, v')

generateDOT :: DependencyGraph -> Text
generateDOT graph =
  let nodes = M.elems (dgNodes graph)
      edges = S.toList (dgEdges graph)
      nodeLines = map generateNodeLine nodes
      edgeLines = map generateEdgeLine edges
  in T.unlines $
       [ "digraph DependencyGraph {"
       , "  rankdir=LR;"
       , "  node [fontname=\"Arial\", fontsize=10];"
       , "  edge [fontname=\"Arial\", fontsize=8];"
       , ""
       ] ++ nodeLines ++ [""] ++ edgeLines ++ ["}"]
  where
    generateNodeLine ni =
      let hashStr = unHash (niHash ni)
          color = nodeTypeToColor (niType ni)
          shape = nodeTypeToShape (niType ni)
          label = escapeText (niLabel ni)
      in T.concat
           [ "  \""
           , hashStr
           , "\" [label=\""
           , label
           , "\", shape="
           , shape
           , ", style=filled, fillcolor=\""
           , color
           , "\"];"
           ]
    generateEdgeLine ei =
      let fromStr = unHash (eiFrom ei)
          toStr = unHash (eiTo ei)
          label = fromMaybe "" (eiLabel ei)
      in if T.null label
           then T.concat ["  \"", fromStr, "\" -> \"", toStr, "\";"]
           else T.concat
                  [ "  \""
                  , fromStr
                  , "\" -> \""
                  , toStr
                  , "\" [label=\""
                  , escapeText label
                  , "\"];"
                  ]

generateDOTIncremental :: DependencyGraph -> Int -> Text
generateDOTIncremental graph maxN =
  let nodes = take maxN $ M.elems (dgNodes graph)
      nodeSet = S.fromList $ map niHash nodes
      edges = filter (\e -> eiFrom e `S.member` nodeSet && eiTo e `S.member` nodeSet) $
              S.toList (dgEdges graph)
      nodeLines = map generateNodeLine nodes
      edgeLines = map generateEdgeLine edges
      truncated = M.size (dgNodes graph) > maxN
  in T.unlines $
       [ "digraph DependencyGraph {"
       , "  rankdir=LR;"
       , "  node [fontname=\"Arial\", fontsize=10];"
       , "  edge [fontname=\"Arial\", fontsize=8];"
       ] ++
       [ "  // Showing " <> T.pack (show (length nodes)) <> " of " <>
         T.pack (show (M.size (dgNodes graph))) <> " nodes" | truncated ] ++
       [ ""
       ] ++ nodeLines ++ [""] ++ edgeLines ++
       [ "}" ]
  where
    generateNodeLine ni =
      let hashStr = unHash (niHash ni)
          color = nodeTypeToColor (niType ni)
          shape = nodeTypeToShape (niType ni)
          label = escapeText (niLabel ni)
      in T.concat
           [ "  \""
           , hashStr
           , "\" [label=\""
           , label
           , "\", shape="
           , shape
           , ", style=filled, fillcolor=\""
           , color
           , "\"];"
           ]
    generateEdgeLine ei =
      let fromStr = unHash (eiFrom ei)
          toStr = unHash (eiTo ei)
          label = fromMaybe "" (eiLabel ei)
      in if T.null label
           then T.concat ["  \"", fromStr, "\" -> \"", toStr, "\";"]
           else T.concat
                  [ "  \""
                  , fromStr
                  , "\" -> \""
                  , toStr
                  , "\" [label=\""
                  , escapeText label
                  , "\"];"
                  ]

generateDependencyDOT :: FilePath -> Hash -> IO Text
generateDependencyDOT path hash = do
  graph <- buildDependencyGraph path hash True True
  return $ generateDOT graph

generateDependencyDOTBounded :: FilePath -> Hash -> Int -> Int -> IO Text
generateDependencyDOTBounded path hash maxDep maxN = do
  graph <- buildDependencyGraphBounded path hash True True maxDep maxN
  let nodeCount = M.size (dgNodes graph)
  return $ if nodeCount > maxN
             then generateDOTIncremental graph maxN
             else generateDOT graph

printHistory :: FilePath -> Hash -> IO ()
printHistory path hash = do
  dot <- generateDependencyDOT path hash
  TIO.putStrLn dot
