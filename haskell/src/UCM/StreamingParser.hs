{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module UCM.StreamingParser
  ( parseModuleStreaming
  , parseModuleStreamingFromFile
  , StreamingParseResult(..)
  ) where

import UCM.AST
import UCM.HashComputer
import UCM.Storage
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Crypto.Hash (hash, Digest, SHA256)
import Database.SQLite.Simple
import Database.SQLite.Simple.QQ
import System.FilePath ((</>))
import Data.Maybe (fromMaybe)

type Parser = Parsec Void Text

sc :: Parser ()
sc = L.space
  space1
  (L.skipLineComment "--")
  (L.skipBlockComment "{-" "-}")

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: Text -> Parser Text
symbol = L.symbol sc

integer :: Parser Integer
integer = lexeme L.decimal

bool :: Parser Bool
bool = (True <$ symbol "True") <|> (False <$ symbol "False")

stringLit :: Parser Text
stringLit = lexeme $ char '"' *> takeWhileP Nothing (/= '"') <* char '"'

identifier :: Parser Text
identifier = lexeme $ do
  c <- letterChar <|> char '_'
  cs <- many (alphaNumChar <|> char '_' <|> char '\'')
  return $ T.pack (c:cs)

varId :: Parser VarId
varId = VarId <$> fromIntegral . T.length <$> identifier

typeParser :: Parser Type
typeParser = buildExpressionParser typeOps typeAtom <?> "type"
  where
    typeOps = [ [InfixR (TFun <$ symbol "->")] ]
    typeAtom = choice
      [ TInt <$ symbol "Int"
      , TBool <$ symbol "Bool"
      , TString <$ symbol "String"
      , TList <$> (symbol "[" *> typeParser <* symbol "]")
      , TPair <$> (symbol "(" *> typeParser <* symbol "," <*> typeParser <* symbol ")")
      , between (symbol "(") (symbol ")") typeParser
      ]

literal :: Parser Literal
literal = choice
  [ LInt <$> integer
  , LBool <$> bool
  , LString <$> stringLit
  ]

patternParser :: Parser Pattern
patternParser = buildExpressionParser patOps patAtom <?> "pattern"
  where
    patOps = [ [InfixR (PCons <$ symbol ":")] ]
    patAtom = choice
      [ PLit <$> literal
      , PNil <$ symbol "[]"
      , PVar <$> varId
      , PPair <$> (symbol "(" *> patternParser <* symbol "," <*> patternParser <* symbol ")")
      , between (symbol "(") (symbol ")") patternParser
      ]

binOp :: Parser BinOp
binOp = choice
  [ Add <$ symbol "+"
  , Sub <$ symbol "-"
  , Mul <$ symbol "*"
  , Div <$ symbol "/"
  , Eq <$ symbol "=="
  , Neq <$ symbol "!="
  , Lt <$ symbol "<"
  , Gt <$ symbol ">"
  , And <$ symbol "&&"
  , Or <$ symbol "||"
  ]

exprParser :: Parser Expr
exprParser = buildExpressionParser exprOps exprAtom <?> "expression"
  where
    exprOps =
      [ [InfixL (EBinOp Mul <$ symbol "*"), InfixL (EBinOp Div <$ symbol "/")]
      , [InfixL (EBinOp Add <$ symbol "+"), InfixL (EBinOp Sub <$ symbol "-")]
      , [InfixN (EBinOp Eq <$ symbol "=="), InfixN (EBinOp Neq <$ symbol "!=")
        , InfixN (EBinOp Lt <$ symbol "<"), InfixN (EBinOp Gt <$ symbol ">")]
      , [InfixL (EBinOp And <$ symbol "&&")]
      , [InfixL (EBinOp Or <$ symbol "||")]
      ]
    exprAtom = choice
      [ ELit <$> literal
      , ifExpr
      , letExpr
      , lambdaExpr
      , matchExpr
      , listExpr
      , pairExpr
      , EVar <$> varId
      , between (symbol "(") (symbol ")") exprParser
      ] <**> (appHelper <|> pure id)
    appHelper = do
      args <- some exprAtom
      return $ \e -> foldl EApp e args

ifExpr :: Parser Expr
ifExpr = do
  symbol "if"
  cond <- exprParser
  symbol "then"
  thenE <- exprParser
  symbol "else"
  elseE <- exprParser
  return $ EIf cond thenE elseE

letExpr :: Parser Expr
letExpr = do
  symbol "let"
  v <- varId
  symbol "="
  e1 <- exprParser
  symbol "in"
  e2 <- exprParser
  return $ ELet v e1 e2

lambdaExpr :: Parser Expr
lambdaExpr = do
  symbol "\\" <|> symbol "λ"
  v <- varId
  symbol ":"
  t <- typeParser
  symbol "->"
  e <- exprParser
  return $ EAbs v t e

matchExpr :: Parser Expr
matchExpr = do
  symbol "match"
  e <- exprParser
  symbol "with"
  branches <- many $ do
    p <- patternParser
    symbol "->"
    e' <- exprParser
    return (p, e')
  symbol "end"
  return $ EMatch e branches

listExpr :: Parser Expr
listExpr = do
  symbol "["
  items <- sepBy exprParser (symbol ",")
  symbol "]"
  t <- optional $ do
    symbol ":"
    typeParser
  let t' = case t of Just ty -> ty; Nothing -> TInt
  return $ foldr ECons (ENil t') items

pairExpr :: Parser Expr
pairExpr = do
  symbol "("
  e1 <- exprParser
  symbol ","
  e2 <- exprParser
  symbol ")"
  return $ EPair e1 e2

functionDef :: Parser FunctionDef
functionDef = do
  name <- identifier
  symbol ":"
  t <- typeParser
  symbol ";"
  name' <- identifier
  args <- many varId
  symbol "="
  body <- exprParser
  symbol ";"
  let paramTypes = decomposeFunType t
      nParams = length args
      argTypes = take nParams paramTypes ++ repeat TInt
      body' = foldr (\(v, vt) e -> EAbs v vt e) body (zip args argTypes)
  return $ FunctionDef name' t body' (Just t)

moduleHeader :: Parser (Text, Maybe [Text])
moduleHeader = do
  sc
  symbol "module"
  name <- identifier
  symbol "where"
  exports <- optional $ between (symbol "(") (symbol ")") (sepBy identifier (symbol ","))
  return (name, exports)

data StreamingParseResult = StreamingParseResult
  { sprModuleName :: Text
  , sprExports :: [Text]
  , sprFuncHashes :: [(Text, Hash)]
  , sprModuleHash :: Hash
  }

parseModuleStreamingFromFile
  :: FilePath
  -> FilePath
  -> IO (Either String StreamingParseResult)
parseModuleStreamingFromFile repoPath filePath = do
  content <- TIO.readFile filePath
  case parse moduleHeader "" content of
    Left err -> return $ Left $ errorBundlePretty err
    Right (modName, exports) -> do
      let restContent = case T.breakOn "where" content of
                          (_, rest) -> T.drop (T.length "where") rest
      case parse (sc *> many functionDef <* eof) "" restContent of
        Left err -> return $ Left $ errorBundlePretty err
        Right funcs -> do
          funcHashes <- processFunctionsStreaming repoPath modName funcs
          let modHash = computeModuleHash modName funcHashes exports
              exports' = case exports of
                           Just es -> es
                           Nothing -> map fst funcHashes
          return $ Right $ StreamingParseResult
            { sprModuleName = modName
            , sprExports = exports'
            , sprFuncHashes = funcHashes
            , sprModuleHash = modHash
            }

processFunctionsStreaming
  :: FilePath
  -> Text
  -> [FunctionDef]
  -> IO [(Text, Hash)]
processFunctionsStreaming repoPath modName funcs = do
  go funcs []
  where
    go [] acc = return $ reverse acc
    go (f:fs) acc = do
      let h = hashFunction f
      exists <- hashExists repoPath h
      h' <- if exists
               then do
                 putStrLn $ "  Reusing: " ++ T.unpack (funcName f) ++ " -> " ++ T.unpack (unHash h)
                 return h
               else do
                 conn <- openRepoDb repoPath
                 let bytes = toBytes f
                 execute conn
                   "INSERT INTO nodes (hash, node_type, name, data) VALUES (?, 'function', ?, ?)"
                   (unHash h, funcName f, bytes)
                 case funcTypeSignature f of
                   Just sig ->
                     execute conn
                       "INSERT INTO metadata (hash, key, value) VALUES (?, 'type_signature', ?)"
                       (unHash h, T.pack (show sig))
                   Nothing -> return ()
                 close conn
                 let exprHash = hashExpression (funcBody f)
                 storeDependencies repoPath h [exprHash]
                 putStrLn $ "  Added: " ++ T.unpack (funcName f) ++ " -> " ++ T.unpack (unHash h)
                 return h
      go fs ((funcName f, h') : acc)

computeModuleHash :: Text -> [(Text, Hash)] -> Maybe [Text] -> Hash
computeModuleHash modName funcHashes exports =
  let modBytes = mconcat (map (\(n, h) -> BC.pack (T.unpack n) <> BC.pack (T.unpack (unHash h))) funcHashes) <>
                 BC.pack (T.unpack modName) <>
                 BC.pack (T.unpack (T.intercalate "," (fromMaybe (map fst funcHashes) exports)))
  in Hash $ T.pack $ show (hash modBytes :: Digest SHA256)
