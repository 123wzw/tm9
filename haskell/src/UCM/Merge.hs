{-# LANGUAGE OverloadedStrings #-}

module UCM.Merge
  ( MergeResult(..)
  , Conflict(..)
  , ConflictNode(..)
  , mergeModules
  , mergeBranches
  , mergeCommits
  , detectRenames
  , resolveRenameConflicts
  , structuralMerge
  ) where

import UCM.AST
import UCM.HashComputer
import UCM.Storage (getCommit, listCommits)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Map (Map)
import qualified Data.Map as M
import Data.Set (Set)
import qualified Data.Set as S
import Data.Maybe (mapMaybe, fromMaybe, catMaybes)
import Data.List (find, partition)

data Conflict
  = RenameConflict
      { baseHash :: Hash
      , baseName :: Text
      , branchAName :: Text
      , branchBName :: Text
      }
  | SemanticConflict
      { funcName :: Text
      , branchAHash :: Hash
      , branchBHash :: Hash
      }
  | DefinitionConflict
      { funcName :: Text
      , branchAExists :: Bool
      , branchBExists :: Bool
      }
  deriving (Eq, Ord, Show)

data ConflictNode = ConflictNode
  { cnBaseName :: Text
  , cnBaseHash :: Hash
  , cnOptionA :: FunctionDef
  , cnOptionB :: FunctionDef
  , cnConflictType :: Conflict
  } deriving (Eq, Show)

data MergeResult a
  = MergeSuccess a [(Text, Text)]
  | MergeConflicted a [ConflictNode] [(Text, Text)]
  | MergeFailed [Conflict]
  deriving (Eq, Show)

detectRenames :: Module -> Module -> Map Hash [(Text, Text)]
detectRenames modA modB =
  let funcsA = modFunctions modA
      funcsB = modFunctions modB
      hashMapA = M.fromListWith (++) [(hashFunction f, [(funcName f, modName modA)]) | f <- funcsA]
      hashMapB = M.fromListWith (++) [(hashFunction f, [(funcName f, modName modB)]) | f <- funcsB]
      allHashes = M.keysSet hashMapA `S.union` M.keysSet hashMapB
  in S.foldl' collectRenames M.empty allHashes
  where
    collectRenames h acc =
      let namesA = fromMaybe [] (M.lookup h hashMapA)
          namesB = fromMaybe [] (M.lookup h hashMapB)
          renames = [(aName, bName) | (aName, _) <- namesA, (bName, _) <- namesB, aName /= bName]
      in if null renames then acc else M.insert h renames acc

type RenameMap = Map Hash (Text, Text)

buildRenameMap :: Module -> Module -> Module -> RenameMap
buildRenameMap base modA modB =
  let baseHashToName = M.fromList [(hashFunction f, funcName f) | f <- modFunctions base]
      aHashToName = M.fromList [(hashFunction f, funcName f) | f <- modFunctions modA]
      bHashToName = M.fromList [(hashFunction f, funcName f) | f <- modFunctions modB]
      allHashes = M.keysSet baseHashToName `S.union` M.keysSet aHashToName `S.union` M.keysSet bHashToName
  in S.foldl' processHash M.empty allHashes
  where
    processHash h acc =
      let baseName = M.lookup h baseHashToName
          aName = M.lookup h aHashToName
          bName = M.lookup h bHashToName
      in case (aName, bName) of
           (Just an, Just bn) -> M.insert h (an, bn) acc
           _ -> acc

resolveRenameConflicts
  :: Module
  -> Module
  -> Module
  -> ([Conflict], [(Text, Text)])
resolveRenameConflicts base modA modB =
  let renameMap = buildRenameMap base modA modB
      baseNameToHash = M.fromList [(funcName f, hashFunction f) | f <- modFunctions base]
      aNameToHash = M.fromList [(funcName f, hashFunction f) | f <- modFunctions modA]
      bNameToHash = M.fromList [(funcName f, hashFunction f) | f <- modFunctions modB]
      allNames = M.keysSet baseNameToHash `S.union` M.keysSet aNameToHash `S.union` M.keysSet bNameToHash
  in S.foldl' checkName ([], []) allNames
  where
    checkName name (conflicts, renames) =
      let baseHash = M.lookup name baseNameToHash
          aHash = M.lookup name aNameToHash
          bHash = M.lookup name bNameToHash
      in case (baseHash, aHash, bHash) of
           (Just bh, Just ah, Just bhash) ->
             if ah == bhash
               then (conflicts, renames)
               else if ah == bh
                 then (conflicts, renames)
                 else if bhash == bh
                   then (conflicts, renames)
                   else
                     let mRename = M.lookup bh renameMap
                     in case mRename of
                          Just (aName, bName) | aName /= bName ->
                            (RenameConflict bh name aName bName : conflicts, renames)
                          _ -> (conflicts, renames)
           _ -> (conflicts, renames)

structuralMerge :: Expr -> Expr -> Expr -> Expr
structuralMerge base a b =
  if hashExpression a == hashExpression b
    then a
    else if hashExpression a == hashExpression base
      then b
      else if hashExpression b == hashExpression base
        then a
        else mergeExpr base a b
  where
    mergeExpr :: Expr -> Expr -> Expr -> Expr
    mergeExpr (EAbs v1 t1 b1) (EAbs v2 t2 b2) (EAbs v3 t3 b3)
      | t1 == t2 && t1 == t3 = EAbs v1 t1 (structuralMerge b1 b2 b3)
    mergeExpr (EApp f1 x1) (EApp f2 x2) (EApp f3 x3) =
      EApp (structuralMerge f1 f2 f3) (structuralMerge x1 x2 x3)
    mergeExpr (ELet v1 e1 b1) (ELet v2 e2 b2) (ELet v3 e3 b3) =
      ELet v1 (structuralMerge e1 e2 e3) (structuralMerge b1 b2 b3)
    mergeExpr (EBinOp o1 l1 r1) (EBinOp o2 l2 r2) (EBinOp o3 l3 r3)
      | o1 == o2 && o1 == o3 = EBinOp o1 (structuralMerge l1 l2 l3) (structuralMerge r1 r2 r3)
    mergeExpr (EIf c1 t1 e1) (EIf c2 t2 e2) (EIf c3 t3 e3) =
      EIf (structuralMerge c1 c2 c3) (structuralMerge t1 t2 t3) (structuralMerge e1 e2 e3)
    mergeExpr (EPair l1 r1) (EPair l2 r2) (EPair l3 r3) =
      EPair (structuralMerge l1 l2 l3) (structuralMerge r1 r2 r3)
    mergeExpr (EProj1 e1) (EProj1 e2) (EProj1 e3) =
      EProj1 (structuralMerge e1 e2 e3)
    mergeExpr (EProj2 e1) (EProj2 e2) (EProj2 e3) =
      EProj2 (structuralMerge e1 e2 e3)
    mergeExpr (ECons h1 t1) (ECons h2 t2) (ECons h3 t3) =
      ECons (structuralMerge h1 h2 h3) (structuralMerge t1 t2 t3)
    mergeExpr (ENil t1) (ENil t2) (ENil t3)
      | t1 == t2 && t1 == t3 = ENil t1
    mergeExpr (ELit l1) (ELit l2) (ELit l3)
      | l1 == l2 = ELit l2
      | l1 == l3 = ELit l3
      | otherwise = ELit l1
    mergeExpr (EVar v1) (EVar v2) (EVar v3)
      | v1 == v2 = EVar v2
      | v1 == v3 = EVar v3
      | otherwise = EVar v1
    mergeExpr _ a' _ = a'

mergeFunctionDefs
  :: FunctionDef
  -> FunctionDef
  -> FunctionDef
  -> MergeResult FunctionDef
mergeFunctionDefs base a b =
  let baseHash = hashFunction base
      aHash = hashFunction a
      bHash = hashFunction b
  in if aHash == bHash
       then if funcName a == funcName b
              then MergeSuccess a []
              else MergeConflicted a
                [ ConflictNode
                    { cnBaseName = funcName base
                    , cnBaseHash = baseHash
                    , cnOptionA = a
                    , cnOptionB = b
                    , cnConflictType = RenameConflict baseHash (funcName base) (funcName a) (funcName b)
                    }
                ]
                [(funcName a, funcName b)]
       else if aHash == baseHash
         then MergeSuccess b []
         else if bHash == baseHash
           then MergeSuccess a []
           else
             let mergedBody = structuralMerge (funcBody base) (funcBody a) (funcBody b)
                 mergedSig = case (funcTypeSignature a, funcTypeSignature b) of
                   (Just sa, Just sb) | sa == sb -> Just sa
                   (Just sa, _) -> Just sa
                   (_, Just sb) -> Just sb
                   _ -> Nothing
                 mergedFunc = a { funcBody = mergedBody, funcTypeSignature = mergedSig }
             in if funcName a /= funcName b
                  then MergeConflicted mergedFunc
                    [ ConflictNode
                        { cnBaseName = funcName base
                        , cnBaseHash = baseHash
                        , cnOptionA = a
                        , cnOptionB = b
                        , cnConflictType = RenameConflict baseHash (funcName base) (funcName a) (funcName b)
                        }
                    ]
                    [(funcName a, funcName b)]
                  else MergeSuccess mergedFunc []

mergeModules
  :: Module
  -> Module
  -> Module
  -> MergeResult Module
mergeModules base modA modB =
  let baseHashToFuncs = M.fromListWith (++) [(hashFunction f, [f]) | f <- modFunctions base]
      aHashToFuncs = M.fromListWith (++) [(hashFunction f, [f]) | f <- modFunctions modA]
      bHashToFuncs = M.fromListWith (++) [(hashFunction f, [f]) | f <- modFunctions modB]
      aNameToFunc = M.fromList [(funcName f, f) | f <- modFunctions modA]
      bNameToFunc = M.fromList [(funcName f, f) | f <- modFunctions modB]
      allHashes = M.keysSet baseHashToFuncs `S.union` M.keysSet aHashToFuncs `S.union` M.keysSet bHashToFuncs
      (conflicts, mergedFuncs, renames) = S.foldl' processHash ([], [], []) allHashes
  in if null conflicts
       then MergeSuccess
         (Module (modName modA) mergedFuncs (modExports modA ++ modExports modB))
         renames
       else MergeConflicted
         (Module (modName modA) mergedFuncs (modExports modA ++ modExports modB))
         conflicts
         renames
  where
    processHash h (conflicts, funcs, renames) =
      let baseFuncs = fromMaybe [] (M.lookup h baseHashToFuncs)
          aFuncs = fromMaybe [] (M.lookup h aHashToFuncs)
          bFuncs = fromMaybe [] (M.lookup h bHashToFuncs)
      in case (baseFuncs, aFuncs, bFuncs) of
           ([bf], [af], [bf']) ->
             case mergeFunctionDefs bf af bf' of
               MergeSuccess mf r -> (conflicts, mf : funcs, r ++ renames)
               MergeConflicted mf c r -> (c ++ conflicts, mf : funcs, r ++ renames)
               MergeFailed c -> (c ++ conflicts, funcs, renames)
           ([], [af], [bf]) ->
             if hashFunction af == hashFunction bf
               then if funcName af == funcName bName
                      then (conflicts, af : funcs, renames)
                      else ( ConflictNode
                              { cnBaseName = ""
                              , cnBaseHash = h
                              , cnOptionA = af
                              , cnOptionB = bf
                              , cnConflictType = RenameConflict h "" (funcName af) (funcName bf)
                              }
                           : conflicts
                           , funcs
                           , (funcName af, funcName bf) : renames
                           )
               else
                 let aName = funcName af
                     bName' = funcName bf
                 in if aName == bName'
                      then ( ConflictNode
                              { cnBaseName = aName
                              , cnBaseHash = h
                              , cnOptionA = af
                              , cnOptionB = bf
                              , cnConflictType = SemanticConflict aName (hashFunction af) (hashFunction bf)
                              }
                           : conflicts
                           , funcs
                           , renames
                           )
                      else (conflicts, af : bf : funcs, (aName, bName') : renames)
           ([bf], [af], []) -> (conflicts, af : funcs, renames)
           ([bf], [], [bf']) -> (conflicts, bf' : funcs, renames)
           ([], [af], []) -> (conflicts, af : funcs, renames)
           ([], [], [bf']) -> (conflicts, bf' : funcs, renames)
           _ -> (conflicts, funcs, renames)

mergeCommits
  :: Commit
  -> Commit
  -> Commit
  -> Map Text Module
  -> MergeResult Commit
mergeCommits base a b moduleMap =
  let baseMods = M.fromList (commitModules base)
      aMods = M.fromList (commitModules a)
      bMods = M.fromList (commitModules b)
      allModNames = M.keysSet baseMods `S.union` M.keysSet aMods `S.union` M.keysSet bMods
      (conflicts, mergedMods, allRenames) = S.foldl' processMod ([], [], []) allModNames
  in if null conflicts
       then
         let mergedCommit = Commit
               { commitHash = Hash ""
               , commitModules = mergedMods
               , commitParent = Just (commitHash base)
               , commitMessage = "Merge: " <> commitMessage a <> " and " <> commitMessage b
               }
             finalHash = computeHash mergedCommit
         in MergeSuccess (mergedCommit { commitHash = finalHash }) allRenames
       else MergeConflicted
         (Commit
           { commitHash = Hash ""
           , commitModules = mergedMods
           , commitParent = Just (commitHash base)
           , commitMessage = "Merge (with conflicts): " <> commitMessage a <> " and " <> commitMessage b
           })
         conflicts
         allRenames
  where
    processMod name (conflicts, mods, renames) =
      let baseHash = M.lookup name baseMods
          aHash = M.lookup name aMods
          bHash = M.lookup name bMods
          baseMod = baseHash >>= \h -> M.lookup name moduleMap
          aMod = aHash >>= \h -> M.lookup name moduleMap
          bMod = bHash >>= \h -> M.lookup name moduleMap
      in case (baseMod, aMod, bMod) of
           (Just bm, Just am, Just bm') ->
             case mergeModules bm am bm' of
               MergeSuccess mm r ->
                 let h = hashModule mm
                 in (conflicts, (name, h) : mods, r ++ renames)
               MergeConflicted mm c r ->
                 let h = hashModule mm
                 in (c ++ conflicts, (name, h) : mods, r ++ renames)
               MergeFailed c -> (c ++ conflicts, mods, renames)
           (Nothing, Just am, Just bm) ->
             if hashModule am == hashModule bm
               then
                 let h = hashModule am
                 in (conflicts, (name, h) : mods, renames)
               else
                 case mergeModules am am bm of
                   MergeSuccess mm r ->
                     let h = hashModule mm
                     in (conflicts, (name, h) : mods, r ++ renames)
                   MergeConflicted mm c r ->
                     let h = hashModule mm
                     in (c ++ conflicts, (name, h) : mods, r ++ renames)
                   MergeFailed c -> (c ++ conflicts, mods, renames)
           (Just bm, Just am, Nothing) ->
             let h = hashModule am
             in (conflicts, (name, h) : mods, renames)
           (Just bm, Nothing, Just bm') ->
             let h = hashModule bm'
             in (conflicts, (name, h) : mods, renames)
           (Nothing, Just am, Nothing) ->
             let h = hashModule am
             in (conflicts, (name, h) : mods, renames)
           (Nothing, Nothing, Just bm') ->
             let h = hashModule bm'
             in (conflicts, (name, h) : mods, renames)
           _ -> (conflicts, mods, renames)

mergeBranches
  :: FilePath
  -> Branch
  -> Branch
  -> IO (MergeResult Commit)
mergeBranches path branchA branchB = do
  let headA = branchHead branchA
      headB = branchHead branchB
  mCommitA <- getCommit path headA
  mCommitB <- getCommit path headB
  case (mCommitA, mCommitB) of
    (Just commitA, Just commitB) -> do
      commitsA <- listCommits path headA
      commitsB <- listCommits path headB
      let commonAncestor = find (`elem` commitsB) (reverse commitsA)
      case commonAncestor of
        Just ancestorHash -> do
          mAncestor <- getCommit path ancestorHash
          case mAncestor of
            Just ancestor -> do
              let moduleMap = M.empty
              return $ mergeCommits ancestor commitA commitB moduleMap
            Nothing -> return $ MergeFailed []
        Nothing -> return $ MergeFailed []
    _ -> return $ MergeFailed []
