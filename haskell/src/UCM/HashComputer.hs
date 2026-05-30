{-# LANGUAGE OverloadedStrings #-}

module UCM.HashComputer
  ( hashExpression
  , hashFunction
  , hashModule
  , hashCommit
  , canonicalize
  , collectDependencies
  , computeHash
  , decomposeFunType
  ) where

import UCM.AST
import Data.Text (Text)
import qualified Data.Text as T
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Crypto.Hash (hash, Digest, SHA256)
import qualified Data.Serialize as S
import Data.Maybe (fromMaybe)
import Data.Map (Map)
import qualified Data.Map as M

newtype CanonicalState = CanonicalState
  { varMap :: Map VarId VarId
  } deriving (Show)

emptyCanonicalState :: CanonicalState
emptyCanonicalState = CanonicalState M.empty

canonicalize :: Expr -> Expr
canonicalize e = fst $ runCanonical e emptyCanonicalState 0

runCanonical :: Expr -> CanonicalState -> Int -> (Expr, CanonicalState, Int)
runCanonical expr state counter = case expr of
  ELit l -> (ELit l, state, counter)
  EVar v -> case M.lookup v (varMap state) of
    Just v' -> (EVar v', state, counter)
    Nothing -> (EVar v, state, counter)
  EAbs v t body ->
    let v' = VarId counter
        state' = state { varMap = M.insert v v' (varMap state) }
        (body', state'', counter') = runCanonical body state' (counter + 1)
    in (EAbs v' t body', state'', counter')
  EApp e1 e2 ->
    let (e1', state', counter') = runCanonical e1 state counter
        (e2', state'', counter'') = runCanonical e2 state' counter'
    in (EApp e1' e2', state'', counter'')
  ELet v e1 e2 ->
    let (e1', state', counter') = runCanonical e1 state counter
        v' = VarId counter'
        state'' = state' { varMap = M.insert v v' (varMap state') }
        (e2', state''', counter'') = runCanonical e2 state'' (counter' + 1)
    in (ELet v' e1' e2', state''', counter'')
  EBinOp op e1 e2 ->
    let (e1', state', counter') = runCanonical e1 state counter
        (e2', state'', counter'') = runCanonical e2 state' counter'
    in (EBinOp op e1' e2', state'', counter'')
  EIf cond e1 e2 ->
    let (cond', state', counter') = runCanonical cond state counter
        (e1', state'', counter'') = runCanonical e1 state' counter'
        (e2', state''', counter''') = runCanonical e2 state'' counter''
    in (EIf cond' e1' e2', state''', counter''')
  EPair e1 e2 ->
    let (e1', state', counter') = runCanonical e1 state counter
        (e2', state'', counter'') = runCanonical e2 state' counter'
    in (EPair e1' e2', state'', counter'')
  EProj1 e ->
    let (e', state', counter') = runCanonical e state counter
    in (EProj1 e', state', counter')
  EProj2 e ->
    let (e', state', counter') = runCanonical e state counter
    in (EProj2 e', state', counter')
  ECons e1 e2 ->
    let (e1', state', counter') = runCanonical e1 state counter
        (e2', state'', counter'') = runCanonical e2 state' counter'
    in (ECons e1' e2', state'', counter'')
  ENil t -> (ENil t, state, counter)
  EMatch e branches ->
    let (e', state', counter') = runCanonical e state counter
        (branches', state'', counter'') = foldl processBranch ([], state', counter') branches
    in (EMatch e' (reverse branches'), state'', counter'')
  where
    processBranch (bs, s, c) (p, be) =
      let (p', s', c') = runCanonicalPattern p s c
          (be', s'', c'') = runCanonical be s' c'
      in ((p', be') : bs, s'', c'')

runCanonicalPattern :: Pattern -> CanonicalState -> Int -> (Pattern, CanonicalState, Int)
runCanonicalPattern pat state counter = case pat of
  PLit l -> (PLit l, state, counter)
  PVar v ->
    let v' = VarId counter
        state' = state { varMap = M.insert v v' (varMap state) }
    in (PVar v', state', counter + 1)
  PCons p1 p2 ->
    let (p1', state', counter') = runCanonicalPattern p1 state counter
        (p2', state'', counter'') = runCanonicalPattern p2 state' counter'
    in (PCons p1' p2', state'', counter'')
  PNil -> (PNil, state, counter)
  PPair p1 p2 ->
    let (p1', state', counter') = runCanonicalPattern p1 state counter
        (p2', state'', counter'') = runCanonicalPattern p2 state' counter'
    in (PPair p1' p2', state'', counter'')

class Serializable a where
  toBytes :: a -> ByteString

instance Serializable Literal where
  toBytes (LInt n) = B.pack [0] <> S.encode n
  toBytes (LBool b) = B.pack [1] <> (if b then B.pack [1] else B.pack [0])
  toBytes (LString s) = B.pack [2] <> BC.pack (T.unpack s)

instance Serializable Type where
  toBytes TInt = B.pack [0]
  toBytes TBool = B.pack [1]
  toBytes TString = B.pack [2]
  toBytes (TFun t1 t2) = B.pack [3] <> toBytes t1 <> toBytes t2
  toBytes (TPair t1 t2) = B.pack [4] <> toBytes t1 <> toBytes t2
  toBytes (TList t) = B.pack [5] <> toBytes t

instance Serializable BinOp where
  toBytes Add = B.pack [0]
  toBytes Sub = B.pack [1]
  toBytes Mul = B.pack [2]
  toBytes Div = B.pack [3]
  toBytes Eq = B.pack [4]
  toBytes Neq = B.pack [5]
  toBytes Lt = B.pack [6]
  toBytes Gt = B.pack [7]
  toBytes And = B.pack [8]
  toBytes Or = B.pack [9]

instance Serializable VarId where
  toBytes (VarId n) = S.encode n

instance Serializable Pattern where
  toBytes (PLit l) = B.pack [0] <> toBytes l
  toBytes (PVar v) = B.pack [1] <> toBytes v
  toBytes (PCons p1 p2) = B.pack [2] <> toBytes p1 <> toBytes p2
  toBytes PNil = B.pack [3]
  toBytes (PPair p1 p2) = B.pack [4] <> toBytes p1 <> toBytes p2

instance Serializable Expr where
  toBytes (ELit l) = B.pack [0] <> toBytes l
  toBytes (EVar v) = B.pack [1] <> toBytes v
  toBytes (EAbs v t e) = B.pack [2] <> toBytes v <> toBytes t <> toBytes e
  toBytes (EApp e1 e2) = B.pack [3] <> toBytes e1 <> toBytes e2
  toBytes (ELet v e1 e2) = B.pack [4] <> toBytes v <> toBytes e1 <> toBytes e2
  toBytes (EBinOp op e1 e2) = B.pack [5] <> toBytes op <> toBytes e1 <> toBytes e2
  toBytes (EIf c e1 e2) = B.pack [6] <> toBytes c <> toBytes e1 <> toBytes e2
  toBytes (EPair e1 e2) = B.pack [7] <> toBytes e1 <> toBytes e2
  toBytes (EProj1 e) = B.pack [8] <> toBytes e
  toBytes (EProj2 e) = B.pack [9] <> toBytes e
  toBytes (ECons e1 e2) = B.pack [10] <> toBytes e1 <> toBytes e2
  toBytes (ENil t) = B.pack [11] <> toBytes t
  toBytes (EMatch e bs) = B.pack [12] <> toBytes e <> mconcat (map (\(p, be) -> toBytes p <> toBytes be) bs)

instance Serializable FunctionDef where
  toBytes (FunctionDef _ t body sig) =
    case sig of
      Just sigType -> B.pack [1] <> toBytes t <> toBytes sigType <> toBytes (canonicalize body)
      Nothing      -> B.pack [0] <> toBytes t <> toBytes (canonicalize body)

instance Serializable Module where
  toBytes (Module _ funcs exports) =
    mconcat (map toBytes (map canonicalizeFunc funcs)) <>
    BC.pack (T.unpack (T.intercalate "," exports))
    where
      canonicalizeFunc f = f { funcBody = canonicalize (funcBody f) }

instance Serializable Commit where
  toBytes c =
    mconcat (map (\(n, h) -> BC.pack (T.unpack n) <> unHashBytes h) (commitModules c)) <>
    maybe B.empty unHashBytes (commitParent c) <>
    BC.pack (T.unpack (commitMessage c))
    where
      unHashBytes (Hash h) = BC.pack (T.unpack h)

computeHash :: Serializable a => a -> Hash
computeHash x = Hash $ T.pack $ show (hash (toBytes x) :: Digest SHA256)

hashExpression :: Expr -> Hash
hashExpression = computeHash . canonicalize

hashFunction :: FunctionDef -> Hash
hashFunction = computeHash

hashModule :: Module -> Hash
hashModule = computeHash

hashCommit :: Commit -> Hash
hashCommit c = c { commitHash = computeHash c } `seq` computeHash c

collectDependencies :: Expr -> [Hash]
collectDependencies = go M.empty
  where
    go _ (ELit _) = []
    go m (EVar v) =
      case M.lookup v m of
        Just h -> [h]
        Nothing -> []
    go m (EAbs v _ e) = go (M.delete v m) e
    go m (EApp e1 e2) = go m e1 ++ go m e2
    go m (ELet v e1 e2) = go m e1 ++ go (M.delete v m) e2
    go m (EBinOp _ e1 e2) = go m e1 ++ go m e2
    go m (EIf c e1 e2) = go m c ++ go m e1 ++ go m e2
    go m (EPair e1 e2) = go m e1 ++ go m e2
    go m (EProj1 e) = go m e
    go m (EProj2 e) = go m e
    go m (ECons e1 e2) = go m e1 ++ go m e2
    go _ (ENil _) = []
    go m (EMatch e bs) = go m e ++ concatMap (goBranch m) bs
    goBranch m (p, e) = go (foldl removePatVar m (patVars p)) e
    patVars (PVar v) = [v]
    patVars (PCons p1 p2) = patVars p1 ++ patVars p2
    patVars (PPair p1 p2) = patVars p1 ++ patVars p2
    patVars _ = []
    removePatVar m v = M.delete v m

collectFunctionDependencies :: FunctionDef -> [Hash]
collectFunctionDependencies = collectDependencies . funcBody

decomposeFunType :: Type -> [Type]
decomposeFunType (TFun t1 t2) = t1 : decomposeFunType t2
decomposeFunType t = [t]

collectModuleDependencies :: Module -> [Hash]
collectModuleDependencies m =
  let funcHashes = map hashFunction (modFunctions m)
      nameMap = M.fromList (zip (map funcName (modFunctions m)) funcHashes)
  in concatMap collectFunctionDependencies (modFunctions m)
