{-# LANGUAGE OverloadedStrings #-}

module Main where

import UCM.AST
import UCM.Parser
import UCM.HashComputer
import UCM.Storage
import UCM.Merge
import UCM.History
import UCM.StreamingParser
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Environment (getArgs)
import System.Exit (exitSuccess, exitFailure)
import Data.Maybe (fromMaybe)
import Data.Aeson (encode, decode, ToJSON, FromJSON)
import GHC.Generics (Generic)
import qualified Data.ByteString.Lazy.Char8 as BSL8

data Command
  = CmdInit FilePath
  | CmdAdd FilePath FilePath Text
  | CmdMerge FilePath Text Text
  | CmdHistory FilePath Text Int Int
  | CmdHistoryFiltered FilePath Text Int Int Text Text Text
  | CmdParse FilePath
  | CmdHash FilePath
  deriving (Show)

data AddResult = AddResult
  { addSuccess :: Bool
  , addHash :: Text
  , addMessage :: Text
  } deriving (Show, Generic, ToJSON, FromJSON)

data MergeConflictNode = MergeConflictNode
  { mcnBaseName :: Text
  , mcnBaseHash :: Text
  , mcnOptionAName :: Text
  , mcnOptionBName :: Text
  , mcnConflictType :: Text
  } deriving (Show, Generic, ToJSON, FromJSON)

data MergeResultOutput = MergeResultOutput
  { mergeSuccess :: Bool
  , mergeHasConflicts :: Bool
  , mergeHash :: Maybe Text
  , mergeConflicts :: [Text]
  , mergeConflictNodes :: [MergeConflictNode]
  , mergeRenames :: [(Text, Text)]
  , mergeMessage :: Text
  } deriving (Show, Generic, ToJSON, FromJSON)

data HistoryResult = HistoryResult
  { historySuccess :: Bool
  , historyDot :: Text
  , historyMessage :: Text
  } deriving (Show, Generic, ToJSON, FromJSON)

parseArgs :: [String] -> Either String Command
parseArgs [] = Left "No command provided"
parseArgs ("init":path:_) = Right $ CmdInit path
parseArgs ("init":_) = Right $ CmdInit "."
parseArgs ("add":path:file:msg:_) = Right $ CmdAdd path file (T.pack msg)
parseArgs ("add":path:file:_) = Right $ CmdAdd path file "Add file"
parseArgs ("merge":path:branchA:branchB:_) = Right $ CmdMerge path (T.pack branchA) (T.pack branchB)
parseArgs ("history":path:hash:depth:maxNodes:since:until:branch:_) =
  case (readMaybe depth, readMaybe maxNodes) of
    (Just d, Just m) -> Right $ CmdHistoryFiltered path (T.pack hash) d m (T.pack since) (T.pack until) (T.pack branch)
    _ -> Right $ CmdHistoryFiltered path (T.pack hash) 3 1000 (T.pack since) (T.pack until) (T.pack branch)
parseArgs ("history":path:hash:depth:maxNodes:_) =
  case (readMaybe depth, readMaybe maxNodes) of
    (Just d, Just m) -> Right $ CmdHistory path (T.pack hash) d m
    _ -> Right $ CmdHistory path (T.pack hash) 3 1000
parseArgs ("history":path:hash:_) = Right $ CmdHistory path (T.pack hash) 3 1000
parseArgs ("parse":file:_) = Right $ CmdParse file
parseArgs ("hash":file:_) = Right $ CmdHash file
parseArgs (cmd:_) = Left $ "Unknown command: " ++ cmd

readMaybe :: Read a => String -> Maybe a
readMaybe s = case reads s of
  [(x, "")] -> Just x
  _ -> Nothing

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> do
      putStrLn err
      printUsage
      exitFailure
    Right cmd -> runCommand cmd

printUsage :: IO ()
printUsage = do
  putStrLn ""
  putStrLn "Usage:"
  putStrLn "  ucm-core init [path]           Initialize a new UCM repository"
  putStrLn "  ucm-core add <path> <file> [msg]  Add a file to the repository"
  putStrLn "  ucm-core merge <path> <branchA> <branchB>  Merge two branches"
  putStrLn "  ucm-core history <path> <hash>  Show dependency graph in DOT format"
  putStrLn "  ucm-core parse <file>           Parse a file and print AST"
  putStrLn "  ucm-core hash <file>            Compute semantic hash of a file"

runCommand :: Command -> IO ()
runCommand (CmdInit path) = do
  initRepo path
  putStrLn "Repository initialized successfully"
  exitSuccess

runCommand (CmdAdd repoPath filePath msg) = do
  result <- parseModuleStreamingFromFile repoPath filePath
  case result of
    Left err -> do
      let addResult = AddResult False "" (T.pack err)
      BSL8.putStrLn $ encode addResult
      exitFailure
    Right spr -> do
      modHash <- addModuleStreaming repoPath (sprModuleName spr) (sprFuncHashes spr) (sprModuleHash spr)
      let commit = Commit
            { commitHash = Hash ""
            , commitModules = [(sprModuleName spr, modHash)]
            , commitParent = Nothing
            , commitMessage = msg
            }
          commitWithHash = commit { commitHash = computeHash commit }
      commitHash <- addCommit repoPath commitWithHash
      branches <- listBranches repoPath
      if T.pack "main" `elem` branches
        then updateBranch repoPath "main" commitHash
        else createBranch repoPath "main" commitHash
      let addResult = AddResult True (unHash commitHash) ("Added " <> sprModuleName spr)
      BSL8.putStrLn $ encode addResult
      exitSuccess

runCommand (CmdMerge repoPath branchAName branchBName) = do
  mBranchA <- getBranch repoPath branchAName
  mBranchB <- getBranch repoPath branchBName
  case (mBranchA, mBranchB) of
    (Just branchA, Just branchB) -> do
      result <- mergeBranches repoPath branchA branchB
      case result of
        MergeSuccess mergedCommit renames -> do
          commitHash <- addCommit repoPath mergedCommit
          updateBranch repoPath branchAName commitHash
          let output = MergeResultOutput
                { mergeSuccess = True
                , mergeHasConflicts = False
                , mergeHash = Just (unHash commitHash)
                , mergeConflicts = []
                , mergeConflictNodes = []
                , mergeRenames = renames
                , mergeMessage = "Merge successful"
                }
          BSL8.putStrLn $ encode output
          exitSuccess
        MergeConflicted mergedCommit conflictNodes renames -> do
          commitHash <- addCommit repoPath mergedCommit
          let conflictMsgs = map (showConflict . cnConflictType) conflictNodes
              conflictNodeOutputs = map toConflictNodeOutput conflictNodes
              output = MergeResultOutput
                { mergeSuccess = True
                , mergeHasConflicts = True
                , mergeHash = Just (unHash commitHash)
                , mergeConflicts = conflictMsgs
                , mergeConflictNodes = conflictNodeOutputs
                , mergeRenames = renames
                , mergeMessage = "Merge completed with conflicts requiring resolution"
                }
          BSL8.putStrLn $ encode output
          exitSuccess
        MergeFailed conflicts -> do
          let conflictMsgs = map showConflict conflicts
              output = MergeResultOutput
                { mergeSuccess = False
                , mergeHasConflicts = True
                , mergeHash = Nothing
                , mergeConflicts = conflictMsgs
                , mergeConflictNodes = []
                , mergeRenames = []
                , mergeMessage = "Merge failed with conflicts"
                }
          BSL8.putStrLn $ encode output
          exitFailure
    _ -> do
      let output = MergeResultOutput
            { mergeSuccess = False
            , mergeHasConflicts = False
            , mergeHash = Nothing
            , mergeConflicts = ["Branch not found"]
            , mergeConflictNodes = []
            , mergeRenames = []
            , mergeMessage = "One or both branches not found"
            }
      BSL8.putStrLn $ encode output
      exitFailure
  where
    showConflict (RenameConflict h base a b) =
      "Rename conflict: " <> unHash h <> " '" <> base <> "' -> '" <> a <> "' vs '" <> b <> "'"
    showConflict (SemanticConflict name ha hb) =
      "Semantic conflict in '" <> name <> "': " <> unHash ha <> " vs " <> unHash hb
    showConflict (DefinitionConflict name a b) =
      "Definition conflict in '" <> name <> "': " <> T.pack (show a) <> " vs " <> T.pack (show b)
    toConflictNodeOutput cn = MergeConflictNode
      { mcnBaseName = cnBaseName cn
      , mcnBaseHash = unHash (cnBaseHash cn)
      , mcnOptionAName = funcName (cnOptionA cn)
      , mcnOptionBName = funcName (cnOptionB cn)
      , mcnConflictType = case cnConflictType cn of
          RenameConflict{} -> "rename"
          SemanticConflict{} -> "semantic"
          DefinitionConflict{} -> "definition"
      }

runCommand (CmdHistory repoPath hashStr maxDepth maxNodes) = do
  let hash = Hash hashStr
  exists <- hashExists repoPath hash
  if exists
    then do
      dot <- generateDependencyDOTBounded repoPath hash maxDepth maxNodes
      let result = HistoryResult True dot "Dependency graph generated"
      BSL8.putStrLn $ encode result
      exitSuccess
    else do
      let result = HistoryResult False "" ("Hash not found: " <> hashStr)
      BSL8.putStrLn $ encode result
      exitFailure

runCommand (CmdHistoryFiltered repoPath hashStr maxDepth maxNodes since until branch) = do
  startHashes <- if T.null branch
    then if T.null since && T.null until
      then return [Hash hashStr]
      else do
        commits <- getCommitsByTimeRange repoPath since until
        return $ if null commits then [Hash hashStr] else map fst commits
    else do
      commits <- getCommitsByBranch repoPath branch
      return $ if null commits then [Hash hashStr] else map fst commits
  dots <- mapM (\h -> generateDependencyDOTBounded repoPath h maxDepth maxNodes) startHashes
  let combinedDot = T.intercalate "\n" dots
      result = HistoryResult True combinedDot "Filtered dependency graph generated"
  BSL8.putStrLn $ encode result
  exitSuccess

runCommand (CmdParse filePath) = do
  content <- TIO.readFile filePath
  case parseModule content of
    Left err -> do
      putStrLn $ "Parse error: " ++ err
      exitFailure
    Right mod -> do
      print mod
      putStrLn $ "Module hash: " ++ T.unpack (unHash (hashModule mod))
      exitSuccess

runCommand (CmdHash filePath) = do
  content <- TIO.readFile filePath
  case parseModule content of
    Left err -> do
      putStrLn $ "Parse error: " ++ err
      exitFailure
    Right mod -> do
      putStrLn $ "Semantic hash: " ++ T.unpack (unHash (hashModule mod))
      putStrLn "Functions:"
      mapM_ (\f -> putStrLn $ "  " ++ T.unpack (funcName f) ++ ": " ++ T.unpack (unHash (hashFunction f))) (modFunctions mod)
      exitSuccess
