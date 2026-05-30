{-# LANGUAGE OverloadedStrings #-}

module UCM.Storage
  ( initRepo
  , addModule
  , addModuleStreaming
  , addFunction
  , addExpression
  , addCommit
  , getModule
  , getFunction
  , getExpression
  , getCommit
  , hashExists
  , hashExistsConn
  , getDependencies
  , getDependents
  , getRecentCommits
  , getCommitsByTimeRange
  , getCommitsByBranch
  , createBranch
  , getBranch
  , listBranches
  , updateBranch
  , listCommits
  , getRepoPath
  , openRepoDb
  ) where

import UCM.AST
import UCM.HashComputer
import Database.SQLite.Simple
import Database.SQLite.Simple.FromRow
import Database.SQLite.Simple.ToField
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import System.Directory (createDirectoryIfMissing, doesDirectoryExist)
import System.FilePath ((</>), takeDirectory)
import Control.Monad (when, forM_)
import Data.Maybe (listToMaybe, fromMaybe)

newtype Repo = Repo FilePath

getRepoPath :: IO FilePath
getRepoPath = return ".ucm"

initRepo :: FilePath -> IO ()
initRepo path = do
  let repoDir = path </> ".ucm"
      dbPath = repoDir </> "ucm.db"
  createDirectoryIfMissing True repoDir
  createDirectoryIfMissing True (repoDir </> "objects")
  conn <- open dbPath
  execute_ conn [sql|
    CREATE TABLE IF NOT EXISTS nodes (
      hash TEXT PRIMARY KEY,
      node_type TEXT NOT NULL,
      name TEXT,
      data BLOB,
      created_at TEXT DEFAULT (datetime('now'))
    )
  |]
  execute_ conn [sql|
    CREATE TABLE IF NOT EXISTS edges (
      from_hash TEXT NOT NULL,
      to_hash TEXT NOT NULL,
      edge_type TEXT NOT NULL DEFAULT 'dependency',
      PRIMARY KEY (from_hash, to_hash, edge_type),
      FOREIGN KEY (from_hash) REFERENCES nodes(hash),
      FOREIGN KEY (to_hash) REFERENCES nodes(hash)
    )
  |]
  execute_ conn [sql|
    CREATE TABLE IF NOT EXISTS metadata (
      hash TEXT NOT NULL,
      key TEXT NOT NULL,
      value TEXT NOT NULL,
      PRIMARY KEY (hash, key),
      FOREIGN KEY (hash) REFERENCES nodes(hash)
    )
  |]
  execute_ conn [sql|
    CREATE TABLE IF NOT EXISTS branches (
      name TEXT PRIMARY KEY,
      head_hash TEXT NOT NULL,
      FOREIGN KEY (head_hash) REFERENCES nodes(hash)
    )
  |]
  execute_ conn [sql|
    CREATE TABLE IF NOT EXISTS commit_modules (
      commit_hash TEXT NOT NULL,
      module_name TEXT NOT NULL,
      module_hash TEXT NOT NULL,
      PRIMARY KEY (commit_hash, module_name),
      FOREIGN KEY (commit_hash) REFERENCES nodes(hash),
      FOREIGN KEY (module_hash) REFERENCES nodes(hash)
    )
  |]
  execute_ conn "CREATE INDEX IF NOT EXISTS idx_nodes_type ON nodes(node_type)"
  execute_ conn "CREATE INDEX IF NOT EXISTS idx_nodes_name ON nodes(name)"
  execute_ conn "CREATE INDEX IF NOT EXISTS idx_nodes_created ON nodes(created_at)"
  execute_ conn "CREATE INDEX IF NOT EXISTS idx_edges_from ON edges(from_hash)"
  execute_ conn "CREATE INDEX IF NOT EXISTS idx_edges_to ON edges(to_hash)"
  execute_ conn "CREATE INDEX IF NOT EXISTS idx_edges_type ON edges(edge_type)"
  execute_ conn "CREATE INDEX IF NOT EXISTS idx_metadata_hash ON metadata(hash)"
  execute_ conn "CREATE INDEX IF NOT EXISTS idx_metadata_key ON metadata(key)"
  execute_ conn "CREATE INDEX IF NOT EXISTS idx_commit_modules_commit ON commit_modules(commit_hash)"
  close conn
  putStrLn $ "Initialized empty UCM repository in " ++ repoDir

hashExists :: FilePath -> Hash -> IO Bool
hashExists path (Hash h) = do
  let dbPath = path </> ".ucm" </> "ucm.db"
  conn <- open dbPath
  [Only count] <- query conn
    "SELECT COUNT(*) FROM nodes WHERE hash = ?"
    (Only h) :: IO [Only Int]
  close conn
  return $ count > 0

storeDependencies :: FilePath -> Hash -> [Hash] -> IO ()
storeDependencies path fromHash deps = do
  let dbPath = path </> ".ucm" </> "ucm.db"
  conn <- open dbPath
  forM_ deps $ \toHash -> do
    execute conn
      "INSERT OR IGNORE INTO edges (from_hash, to_hash, edge_type) VALUES (?, ?, 'dependency')"
      (unHash fromHash, unHash toHash)
  close conn

getDependencies :: FilePath -> Hash -> IO [Hash]
getDependencies path (Hash h) = do
  let dbPath = path </> ".ucm" </> "ucm.db"
  conn <- open dbPath
  rows <- query conn
    "SELECT to_hash FROM edges WHERE from_hash = ? AND edge_type = 'dependency'"
    (Only h) :: IO [Only Text]
  close conn
  return $ map (Hash . fromOnly) rows

getDependents :: FilePath -> Hash -> IO [Hash]
getDependents path (Hash h) = do
  let dbPath = path </> ".ucm" </> "ucm.db"
  conn <- open dbPath
  rows <- query conn
    "SELECT from_hash FROM edges WHERE to_hash = ? AND edge_type = 'dependency'"
    (Only h) :: IO [Only Text]
  close conn
  return $ map (Hash . fromOnly) rows

addExpression :: FilePath -> Expr -> IO Hash
addExpression path expr = do
  let h = hashExpression expr
      dbPath = path </> ".ucm" </> "ucm.db"
      bytes = toBytes expr
  exists <- hashExists path h
  if exists
    then putStrLn ("Reusing existing expression: " ++ T.unpack (unHash h)) >> return h
    else do
      conn <- open dbPath
      execute conn
        "INSERT INTO nodes (hash, node_type, name, data) VALUES (?, 'expression', NULL, ?)"
        (unHash h, bytes)
      close conn
      let deps = collectDependencies expr
      storeDependencies path h deps
      putStrLn ("Added expression: " ++ T.unpack (unHash h))
      return h

addFunction :: FilePath -> FunctionDef -> IO Hash
addFunction path func = do
  let h = hashFunction func
      dbPath = path </> ".ucm" </> "ucm.db"
      bytes = toBytes func
  exists <- hashExists path h
  if exists
    then putStrLn ("Reusing existing function: " ++ T.unpack (funcName func) ++ " -> " ++ T.unpack (unHash h)) >> return h
    else do
      conn <- open dbPath
      execute conn
        "INSERT INTO nodes (hash, node_type, name, data) VALUES (?, 'function', ?, ?)"
        (unHash h, funcName func, bytes)
      case funcTypeSignature func of
        Just sig ->
          execute conn
            "INSERT INTO metadata (hash, key, value) VALUES (?, 'type_signature', ?)"
            (unHash h, T.pack (show sig))
        Nothing -> return ()
      close conn
      let exprHash = hashExpression (funcBody func)
      storeDependencies path h [exprHash]
      putStrLn ("Added function: " ++ T.unpack (funcName func) ++ " -> " ++ T.unpack (unHash h))
      return h

addModule :: FilePath -> Module -> IO Hash
addModule path mod = do
  let h = hashModule mod
      dbPath = path </> ".ucm" </> "ucm.db"
      bytes = toBytes mod
  exists <- hashExists path h
  if exists
    then putStrLn ("Reusing existing module: " ++ T.unpack (modName mod) ++ " -> " ++ T.unpack (unHash h)) >> return h
    else do
      funcHashes <- mapM (addFunction path) (modFunctions mod)
      conn <- open dbPath
      execute conn
        "INSERT INTO nodes (hash, node_type, name, data) VALUES (?, 'module', ?, ?)"
        (unHash h, modName mod, bytes)
      close conn
      storeDependencies path h funcHashes
      putStrLn ("Added module: " ++ T.unpack (modName mod) ++ " -> " ++ T.unpack (unHash h))
      return h

openRepoDb :: FilePath -> IO Connection
openRepoDb path = open (path </> ".ucm" </> "ucm.db")

hashExistsConn :: Connection -> Hash -> IO Bool
hashExistsConn conn (Hash h) = do
  [Only count] <- query conn
    "SELECT COUNT(*) FROM nodes WHERE hash = ?"
    (Only h) :: IO [Only Int]
  return $ count > 0

addModuleStreaming
  :: FilePath
  -> Text
  -> [(Text, Hash)]
  -> Hash
  -> IO Hash
addModuleStreaming path modName funcHashes modHash = do
  exists <- hashExists path modHash
  if exists
    then putStrLn ("Reusing existing module: " ++ T.unpack modName ++ " -> " ++ T.unpack (unHash modHash)) >> return modHash
    else do
      conn <- openRepoDb path
      execute conn
        "INSERT INTO nodes (hash, node_type, name, data) VALUES (?, 'module', ?, ?)"
        (unHash modHash, modName, B.empty)
      close conn
      let depHashes = map snd funcHashes
      storeDependencies path modHash depHashes
      putStrLn ("Added module (streaming): " ++ T.unpack modName ++ " -> " ++ T.unpack (unHash modHash))
      return modHash

getRecentCommits :: FilePath -> Int -> IO [(Hash, Text)]
getRecentCommits path n = do
  conn <- openRepoDb path
  rows <- query conn
    "SELECT hash, name FROM nodes WHERE node_type = 'commit' ORDER BY created_at DESC LIMIT ?"
    (Only n) :: IO [(Text, Text)]
  close conn
  return $ map (\(h, m) -> (Hash h, m)) rows

getCommitsByTimeRange :: FilePath -> Text -> Text -> IO [(Hash, Text)]
getCommitsByTimeRange path startTime endTime = do
  conn <- openRepoDb path
  rows <- query conn
    "SELECT hash, name FROM nodes WHERE node_type = 'commit' AND created_at >= ? AND created_at <= ? ORDER BY created_at DESC"
    (startTime, endTime) :: IO [(Text, Text)]
  close conn
  return $ map (\(h, m) -> (Hash h, m)) rows

getCommitsByBranch :: FilePath -> Text -> IO [(Hash, Text)]
getCommitsByBranch path branchName = do
  conn <- openRepoDb path
  rows <- query conn
    "SELECT head_hash FROM branches WHERE name = ?"
    (Only branchName) :: IO [Only Text]
  case rows of
    [Only headHash] -> do
      commits <- listCommits path (Hash headHash)
      commitInfos <- mapM (\h -> do
        mc <- getCommit path h
        case mc of
          Just c -> return (h, commitMessage c)
          Nothing -> return (h, ""))
        commits
      close conn
      return commitInfos
    _ -> close conn >> return []

addCommit :: FilePath -> Commit -> IO Hash
addCommit path commit = do
  let h = commitHash commit
      dbPath = path </> ".ucm" </> "ucm.db"
      bytes = toBytes commit
  exists <- hashExists path h
  if exists
    then putStrLn ("Reusing existing commit: " ++ T.unpack (unHash h)) >> return h
    else do
      conn <- open dbPath
      execute conn
        "INSERT INTO nodes (hash, node_type, name, data) VALUES (?, 'commit', ?, ?)"
        (unHash h, commitMessage commit, bytes)
      execute conn
        "INSERT INTO metadata (hash, key, value) VALUES (?, 'parent_hash', ?)"
        (unHash h, maybe "" unHash (commitParent commit))
      execute conn
        "INSERT INTO metadata (hash, key, value) VALUES (?, 'message', ?)"
        (unHash h, commitMessage commit)
      forM_ (commitModules commit) $ \(modName, modHash) ->
        execute conn
          "INSERT INTO commit_modules (commit_hash, module_name, module_hash) VALUES (?, ?, ?)"
          (unHash h, modName, unHash modHash)
      close conn
      let depHashes = map snd (commitModules commit) ++ maybe [] (:[]) (commitParent commit)
      storeDependencies path h depHashes
      putStrLn ("Added commit: " ++ T.unpack (unHash h))
      return h

getExpression :: FilePath -> Hash -> IO (Maybe Expr)
getExpression path (Hash h) = do
  let dbPath = path </> ".ucm" </> "ucm.db"
  conn <- open dbPath
  rows <- query conn
    "SELECT data FROM nodes WHERE hash = ? AND node_type = 'expression'"
    (Only h) :: IO [Only ByteString]
  close conn
  case rows of
    [Only bs] -> return $ Just $ deserializeExpr bs
    _ -> return Nothing

getFunction :: FilePath -> Hash -> IO (Maybe FunctionDef)
getFunction path (Hash h) = do
  let dbPath = path </> ".ucm" </> "ucm.db"
  conn <- open dbPath
  rows <- query conn
    "SELECT name, data FROM nodes WHERE hash = ? AND node_type = 'function'"
    (Only h) :: IO [(Text, ByteString)]
  close conn
  case rows of
    [(name, bs)] -> return $ Just $ deserializeFunction name bs
    _ -> return Nothing

getModule :: FilePath -> Hash -> IO (Maybe Module)
getModule path (Hash h) = do
  let dbPath = path </> ".ucm" </> "ucm.db"
  conn <- open dbPath
  rows <- query conn
    "SELECT name, data FROM nodes WHERE hash = ? AND node_type = 'module'"
    (Only h) :: IO [(Text, ByteString)]
  close conn
  case rows of
    [(name, bs)] -> return $ Just $ deserializeModule name bs
    _ -> return Nothing

deserializeExpr :: ByteString -> Expr
deserializeExpr bs = case B.uncons bs of
  Just (0, rest) -> ELit $ deserializeLiteral rest
  Just (1, rest) -> EVar $ deserializeVarId rest
  Just (2, rest) ->
    let (v, rest1) = deserializeVarIdWithRest rest
        (t, rest2) = deserializeTypeWithRest rest1
        e = deserializeExpr rest2
    in EAbs v t e
  Just (3, rest) ->
    let (e1, rest1) = deserializeExprWithRest rest
        e2 = deserializeExpr rest1
    in EApp e1 e2
  Just (4, rest) ->
    let (v, rest1) = deserializeVarIdWithRest rest
        (e1, rest2) = deserializeExprWithRest rest1
        e2 = deserializeExpr rest2
    in ELet v e1 e2
  Just (5, rest) ->
    let (op, rest1) = deserializeBinOpWithRest rest
        (e1, rest2) = deserializeExprWithRest rest1
        e2 = deserializeExpr rest2
    in EBinOp op e1 e2
  Just (6, rest) ->
    let (c, rest1) = deserializeExprWithRest rest
        (e1, rest2) = deserializeExprWithRest rest1
        e2 = deserializeExpr rest2
    in EIf c e1 e2
  Just (7, rest) ->
    let (e1, rest1) = deserializeExprWithRest rest
        e2 = deserializeExpr rest1
    in EPair e1 e2
  Just (8, rest) -> EProj1 $ deserializeExpr rest
  Just (9, rest) -> EProj2 $ deserializeExpr rest
  Just (10, rest) ->
    let (e1, rest1) = deserializeExprWithRest rest
        e2 = deserializeExpr rest1
    in ECons e1 e2
  Just (11, rest) -> ENil $ deserializeType rest
  _ -> error "Invalid expression serialization"

deserializeLiteral :: ByteString -> Literal
deserializeLiteral bs = case B.uncons bs of
  Just (0, rest) -> case S.decode rest of Right n -> LInt n; _ -> error "Invalid int literal"
  Just (1, rest) -> LBool (B.head rest == 1)
  Just (2, rest) -> LString (T.pack (BC.unpack rest))
  _ -> error "Invalid literal serialization"

deserializeType :: ByteString -> Type
deserializeType = fst . deserializeTypeWithRest

deserializeTypeWithRest :: ByteString -> (Type, ByteString)
deserializeTypeWithRest bs = case B.uncons bs of
  Just (0, rest) -> (TInt, rest)
  Just (1, rest) -> (TBool, rest)
  Just (2, rest) -> (TString, rest)
  Just (3, rest) ->
    let (t1, rest1) = deserializeTypeWithRest rest
        (t2, rest2) = deserializeTypeWithRest rest1
    in (TFun t1 t2, rest2)
  Just (4, rest) ->
    let (t1, rest1) = deserializeTypeWithRest rest
        (t2, rest2) = deserializeTypeWithRest rest1
    in (TPair t1 t2, rest2)
  Just (5, rest) ->
    let (t, rest1) = deserializeTypeWithRest rest
    in (TList t, rest1)
  _ -> error "Invalid type serialization"

deserializeVarId :: ByteString -> VarId
deserializeVarId = fst . deserializeVarIdWithRest

deserializeVarIdWithRest :: ByteString -> (VarId, ByteString)
deserializeVarIdWithRest bs = case S.decode bs of
  Right (n, rest) -> (VarId (fromIntegral (n :: Int)), rest)
  _ -> error "Invalid VarId serialization"

deserializeBinOpWithRest :: ByteString -> (BinOp, ByteString)
deserializeBinOpWithRest bs = case B.uncons bs of
  Just (0, rest) -> (Add, rest)
  Just (1, rest) -> (Sub, rest)
  Just (2, rest) -> (Mul, rest)
  Just (3, rest) -> (Div, rest)
  Just (4, rest) -> (Eq, rest)
  Just (5, rest) -> (Neq, rest)
  Just (6, rest) -> (Lt, rest)
  Just (7, rest) -> (Gt, rest)
  Just (8, rest) -> (And, rest)
  Just (9, rest) -> (Or, rest)
  _ -> error "Invalid BinOp serialization"

deserializeExprWithRest :: ByteString -> (Expr, ByteString)
deserializeExprWithRest bs = (deserializeExpr bs, B.drop 1 bs)

deserializeFunction :: Text -> ByteString -> FunctionDef
deserializeFunction name bs =
  let (sigFlag, rest0) = case B.uncons bs of
        Just (0, r) -> (Nothing, r)
        Just (1, r) -> let (sig, r') = deserializeTypeWithRest r in (Just sig, r')
        _ -> (Nothing, bs)
      (t, rest1) = deserializeTypeWithRest rest0
      body = canonicalize $ deserializeExpr rest1
  in FunctionDef name t body sigFlag

deserializeModule :: Text -> ByteString -> Module
deserializeModule name bs =
  Module name [] []

getCommit :: FilePath -> Hash -> IO (Maybe Commit)
getCommit path (Hash h) = do
  let dbPath = path </> ".ucm" </> "ucm.db"
  conn <- open dbPath
  rows <- query conn
    "SELECT name FROM nodes WHERE hash = ? AND node_type = 'commit'"
    (Only h) :: IO [Only Text]
  case rows of
    [Only msg] -> do
      parentRows <- query conn
        "SELECT value FROM metadata WHERE hash = ? AND key = 'parent_hash'"
        (Only h) :: IO [Only Text]
      modRows <- query conn
        "SELECT module_name, module_hash FROM commit_modules WHERE commit_hash = ?"
        (Only h) :: IO [(Text, Text)]
      close conn
      let parentHash = case parentRows of
                         [Only ph] | ph /= "" -> Just (Hash ph)
                         _ -> Nothing
          modules = map (\(n, mh) -> (n, Hash mh)) modRows
      return $ Just $ Commit
        { commitHash = Hash h
        , commitModules = modules
        , commitParent = parentHash
        , commitMessage = msg
        }
    _ -> close conn >> return Nothing

createBranch :: FilePath -> Text -> Hash -> IO ()
createBranch path name headHash = do
  let dbPath = path </> ".ucm" </> "ucm.db"
  conn <- open dbPath
  execute conn [sql|
    INSERT OR REPLACE INTO branches (name, head_hash) VALUES (?, ?)
  |] (name, unHash headHash)
  close conn
  putStrLn ("Created branch: " ++ T.unpack name)

getBranch :: FilePath -> Text -> IO (Maybe Branch)
getBranch path name = do
  let dbPath = path </> ".ucm" </> "ucm.db"
  conn <- open dbPath
  rows <- query conn [sql|
    SELECT name, head_hash FROM branches WHERE name = ?
  |] (Only name) :: IO [(Text, Text)]
  close conn
  case rows of
    [(n, h)] -> return $ Just $ Branch n (Hash h) []
    _ -> return Nothing

listBranches :: FilePath -> IO [Text]
listBranches path = do
  let dbPath = path </> ".ucm" </> "ucm.db"
  conn <- open dbPath
  rows <- query_ conn [sql| SELECT name FROM branches ORDER BY name |] :: IO [Only Text]
  close conn
  return $ map fromOnly rows

updateBranch :: FilePath -> Text -> Hash -> IO ()
updateBranch path name newHead = do
  let dbPath = path </> ".ucm" </> "ucm.db"
  conn <- open dbPath
  execute conn [sql|
    UPDATE branches SET head_hash = ? WHERE name = ?
  |] (unHash newHead, name)
  close conn

listCommits :: FilePath -> Hash -> IO [Hash]
listCommits path startHash = go startHash []
  where
    go h acc = do
      mCommit <- getCommit path h
      case mCommit of
        Nothing -> return acc
        Just c -> case commitParent c of
          Nothing -> return (h : acc)
          Just p -> go p (h : acc)
