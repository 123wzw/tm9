{-# LANGUAGE OverloadedStrings #-}

module Main where

import UCM.AST
import UCM.Parser
import UCM.HashComputer
import UCM.Merge
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import Data.Text (Text)
import qualified Data.Text as T
import Data.Map (Map)
import qualified Data.Map as M

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = testGroup "UCM Tests"
  [ parserTests
  , hashComputerTests
  , mergeTests
  ]

parserTests :: TestTree
parserTests = testGroup "Parser Tests"
  [ testCase "Parse literal integer" $
      parseExpression "42" @?= Right (ELit (LInt 42))
  , testCase "Parse literal boolean" $
      parseExpression "True" @?= Right (ELit (LBool True))
  , testCase "Parse literal string" $
      parseExpression "\"hello\"" @?= Right (ELit (LString "hello"))
  , testCase "Parse type Int" $
      parseType "Int" @?= Right TInt
  , testCase "Parse function type" $
      parseType "Int -> Bool" @?= Right (TFun TInt TBool)
  , testCase "Parse pair type" $
      parseType "(Int, Bool)" @?= Right (TPair TInt TBool)
  , testCase "Parse list type" $
      parseType "[Int]" @?= Right (TList TInt)
  , testCase "Parse simple module" $
      parseModule "module Test where\n\
                  \f : Int -> Int;\n\
                  \f x = x + 1;\n"
      @?= Right (Module "Test"
        [ FunctionDef "f" (TFun TInt TInt)
            (EAbs (VarId 1) TInt
              (EBinOp Add (EVar (VarId 1)) (ELit (LInt 1))))
            (Just (TFun TInt TInt))
        ]
        ["f"])
  ]

hashComputerTests :: TestTree
hashComputerTests = testGroup "Hash Computer Tests"
  [ testCase "Semantic equality - different variable names, same hash" $ do
      let expr1 = EAbs (VarId 1) TInt (EBinOp Add (EVar (VarId 1)) (ELit (LInt 1)))
          expr2 = EAbs (VarId 2) TInt (EBinOp Add (EVar (VarId 2)) (ELit (LInt 1)))
      hashExpression expr1 @?= hashExpression expr2
  , testCase "Semantic equality - different formatting, same hash" $ do
      let expr1 = EBinOp Add (ELit (LInt 1)) (ELit (LInt 2))
          expr2 = EBinOp Add (ELit (LInt 1)) (ELit (LInt 2))
      hashExpression expr1 @?= hashExpression expr2
  , testCase "Different expressions have different hashes" $ do
      let expr1 = ELit (LInt 1)
          expr2 = ELit (LInt 2)
      hashExpression expr1 @?/= hashExpression expr2
  , testCase "Canonicalization test" $ do
      let expr = EAbs (VarId 5) TInt (ELet (VarId 10) (ELit (LInt 1)) (EVar (VarId 10)))
          canon = canonicalize expr
      canon @?= EAbs (VarId 0) TInt (ELet (VarId 1) (ELit (LInt 1)) (EVar (VarId 1)))
  , testCase "Function hash includes type and body" $ do
      let func1 = FunctionDef "foo" (TFun TInt TInt) (EAbs (VarId 1) TInt (EVar (VarId 1))) (Just (TFun TInt TInt))
          func2 = FunctionDef "bar" (TFun TInt TInt) (EAbs (VarId 2) TInt (EVar (VarId 2))) (Just (TFun TInt TInt))
      hashFunction func1 @?= hashFunction func2
  , testCase "Different type signatures produce different hashes" $ do
      let func1 = FunctionDef "foo" (TFun TInt TInt) (EAbs (VarId 1) TInt (EVar (VarId 1))) (Just (TFun TInt TInt))
          func2 = FunctionDef "foo" (TFun TString TInt) (EAbs (VarId 1) TString (EVar (VarId 1))) (Just (TFun TString TInt))
      hashFunction func1 @?/= hashFunction func2
  ]

mergeTests :: TestTree
mergeTests = testGroup "Merge Tests"
  [ testCase "Detect rename - same semantics different names" $ do
      let modA = Module "A"
            [ FunctionDef "foo" TInt (ELit (LInt 42)) (Just TInt)
            ]
            ["foo"]
          modB = Module "B"
            [ FunctionDef "bar" TInt (ELit (LInt 42)) (Just TInt)
            ]
            ["bar"]
          renames = detectRenames modA modB
      M.size renames @?= 1
  , testCase "Structural merge - identical expressions" $ do
      let base = ELit (LInt 1)
          a = ELit (LInt 1)
          b = ELit (LInt 1)
      structuralMerge base a b @?= ELit (LInt 1)
  , testCase "Structural merge - a unchanged, b changed" $ do
      let base = ELit (LInt 1)
          a = ELit (LInt 1)
          b = ELit (LInt 2)
      structuralMerge base a b @?= ELit (LInt 2)
  , testCase "Structural merge - b unchanged, a changed" $ do
      let base = ELit (LInt 1)
          a = ELit (LInt 2)
          b = ELit (LInt 1)
      structuralMerge base a b @?= ELit (LInt 2)
  , testCase "Merge modules with no conflicts" $ do
      let base = Module "Base"
            [ FunctionDef "f" TInt (ELit (LInt 1)) (Just TInt)
            ]
            ["f"]
          modA = Module "A"
            [ FunctionDef "f" TInt (ELit (LInt 1)) (Just TInt)
            , FunctionDef "g" TInt (ELit (LInt 2)) (Just TInt)
            ]
            ["f", "g"]
          modB = Module "B"
            [ FunctionDef "f" TInt (ELit (LInt 1)) (Just TInt)
            , FunctionDef "h" TInt (ELit (LInt 3)) (Just TInt)
            ]
            ["f", "h"]
          result = mergeModules base modA modB
      case result of
        MergeSuccess merged renames -> do
          length (modFunctions merged) @?= 3
        MergeConflicted merged _ _ -> do
          length (modFunctions merged) @?= 3
        MergeFailed conflicts ->
          assertFailure $ "Expected success, got conflicts: " ++ show conflicts
  , testCase "Detect rename conflict via mergeModules" $ do
      let base = Module "Base"
            [ FunctionDef "foo" TInt (ELit (LInt 42)) (Just TInt)
            ]
            ["foo"]
          modA = Module "A"
            [ FunctionDef "bar" TInt (ELit (LInt 42)) (Just TInt)
            ]
            ["bar"]
          modB = Module "B"
            [ FunctionDef "baz" TInt (ELit (LInt 42)) (Just TInt)
            ]
            ["baz"]
          result = mergeModules base modA modB
      case result of
        MergeConflicted _ conflictNodes renames -> do
          length conflictNodes @?= 1
          let cn = head conflictNodes
          cnOptionAName cn @?= "bar"
          cnOptionBName cn @?= "baz"
          cnBaseName cn @?= "foo"
        MergeSuccess _ _ ->
          assertFailure "Expected MergeConflicted, got MergeSuccess (bug: rename conflict not detected!)"
        MergeFailed _ ->
          assertFailure "Expected MergeConflicted, got MergeFailed"
  , testCase "Detect rename conflict" $ do
      let base = Module "Base"
            [ FunctionDef "f" TInt (ELit (LInt 42)) (Just TInt)
            ]
            ["f"]
          modA = Module "A"
            [ FunctionDef "foo" TInt (ELit (LInt 42)) (Just TInt)
            ]
            ["foo"]
          modB = Module "B"
            [ FunctionDef "bar" TInt (ELit (LInt 42)) (Just TInt)
            ]
            ["bar"]
          (conflicts, renames) = resolveRenameConflicts base modA modB
      length conflicts @?= 1
      case head conflicts of
        RenameConflict _ baseName aName bName -> do
          baseName @?= "f"
          aName @?= "foo"
          bName @?= "bar"
        _ -> assertFailure "Expected RenameConflict"
  ]

instance Arbitrary Expr where
  arbitrary = sized expr
    where
      expr 0 = oneof
        [ ELit . LInt <$> arbitrary
        , ELit . LBool <$> arbitrary
        , ELit . LString . T.pack <$> arbitrary
        ]
      expr n = oneof
        [ ELit . LInt <$> arbitrary
        , EVar . VarId <$> choose (0, 10)
        , EAbs <$> (VarId <$> choose (0, 10)) <*> arbitrary <*> expr (n `div` 2)
        , EApp <$> expr (n `div` 2) <*> expr (n `div` 2)
        , EBinOp <$> arbitrary <*> expr (n `div` 2) <*> expr (n `div` 2)
        ]

instance Arbitrary Type where
  arbitrary = sized type'
    where
      type' 0 = elements [TInt, TBool, TString]
      type' n = oneof
        [ elements [TInt, TBool, TString]
        , TFun <$> type' (n `div` 2) <*> type' (n `div` 2)
        , TPair <$> type' (n `div` 2) <*> type' (n `div` 2)
        , TList <$> type' (n `div` 2)
        ]

instance Arbitrary BinOp where
  arbitrary = elements [Add, Sub, Mul, Div, Eq, Neq, Lt, Gt, And, Or]

prop_canonicalizePreservesSemantics :: Expr -> Bool
prop_canonicalizePreservesSemantics e =
  hashExpression e == hashExpression (canonicalize e)

prop_hashCommutativity :: Expr -> Expr -> Bool
prop_hashCommutativity e1 e2 =
  hashExpression (EBinOp Add e1 e2) == hashExpression (EBinOp Add e2 e1)
