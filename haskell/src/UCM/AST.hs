{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}

module UCM.AST where

import GHC.Generics (Generic)
import Data.Hashable (Hashable)
import Data.Text (Text)
import qualified Data.Text as T

newtype VarId = VarId Int
  deriving (Eq, Ord, Show, Generic, Hashable)

data Type
  = TInt
  | TBool
  | TString
  | TFun Type Type
  | TPair Type Type
  | TList Type
  deriving (Eq, Ord, Show, Generic, Hashable)

data Literal
  = LInt Integer
  | LBool Bool
  | LString Text
  deriving (Eq, Ord, Show, Generic, Hashable)

data Expr
  = ELit Literal
  | EVar VarId
  | EAbs VarId Type Expr
  | EApp Expr Expr
  | ELet VarId Expr Expr
  | EBinOp BinOp Expr Expr
  | EIf Expr Expr Expr
  | EPair Expr Expr
  | EProj1 Expr
  | EProj2 Expr
  | ECons Expr Expr
  | ENil Type
  | EMatch Expr [(Pattern, Expr)]
  deriving (Eq, Ord, Show, Generic, Hashable)

data Pattern
  = PLit Literal
  | PVar VarId
  | PCons Pattern Pattern
  | PNil
  | PPair Pattern Pattern
  deriving (Eq, Ord, Show, Generic, Hashable)

data BinOp
  = Add
  | Sub
  | Mul
  | Div
  | Eq
  | Neq
  | Lt
  | Gt
  | And
  | Or
  deriving (Eq, Ord, Show, Generic, Hashable)

data FunctionDef = FunctionDef
  { funcName :: Text
  , funcType :: Type
  , funcBody :: Expr
  , funcTypeSignature :: Maybe Type
  } deriving (Eq, Ord, Show, Generic, Hashable)

data Module = Module
  { modName :: Text
  , modFunctions :: [FunctionDef]
  , modExports :: [Text]
  } deriving (Eq, Ord, Show, Generic, Hashable)

newtype Hash = Hash Text
  deriving (Eq, Ord, Show, Generic, Hashable)

unHash :: Hash -> Text
unHash (Hash h) = h

data HashIndex = HashIndex
  { hiForward :: [(VarId, VarId)]
  , hiBackward :: [(VarId, VarId)]
  } deriving (Eq, Ord, Show, Generic, Hashable)

data Branch = Branch
  { branchName :: Text
  , branchHead :: Hash
  , branchParents :: [Hash]
  } deriving (Eq, Ord, Show, Generic, Hashable)

data Commit = Commit
  { commitHash :: Hash
  , commitModules :: [(Text, Hash)]
  , commitParent :: Maybe Hash
  , commitMessage :: Text
  } deriving (Eq, Ord, Show, Generic, Hashable)
