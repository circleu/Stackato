module Parser where

import Ast
import Data.Void (Void)
import Numeric (readDec, readOct, readBin, readHex)
import Text.Megaparsec (Parsec, noneOf, some, MonadParsec (eof, try), many, (<|>), optional, empty)
import Text.Megaparsec.Char (hspace1, char, eol)
import qualified Text.Megaparsec.Char.Lexer as L
import Control.Monad (void)


type Parser a = Parsec Void String a

sc :: Parser ()
sc = L.space (hspace1 <|> void (char '\\')) (L.skipLineComment "//") (L.skipBlockComment "/*" "*/")
symbol :: String -> Parser String
symbol = L.symbol sc
ident :: Parser String
ident = some (noneOf "\n ()[]?:&+-*/%<>=^|~,.\\") <* sc
parse :: Parser Ast
parse = do
    sc
    a <- many (pStatement <* (eof <|> void eol))
    eof
    return a

pStatement :: Parser Statement
pStatement = pCreate <|> pCondition <|> pLoop <|> Expression <$> pExpression
pCreate = try $ do
    _ <- symbol "create"
    a <- pIdentifier
    _ <- symbol "of"
    b <- pType
    p <- optional $ try $ symbol "at"
    case p of
        Nothing -> return $ Create a b Nothing
        Just _ -> do
            c <- pExpression
            return $ Create a b (Just c)
pCondition = try $ do
    a <- pExpression
    _ <- symbol "?"
    b <- pExpression
    _ <- symbol ":"
    c <- pExpression
    return $ Condition a b c
pLoop = try $ do
    _ <- symbol "loop"
    a <- pExpression
    b <- pExpression
    return $ Loop a b

pExpression :: Parser Expression
pExpression
    =   pChain
    <|> pAddress
    <|> pArithmetic
    <|> pBitwise
    <|> pComparison
    <|> pLogical
    <|> pIn
    <|> pIndexing
    <|> pReference
    <|> pInteger
    <|> pModule
    <|> pIdentifier
    <|> pPop
pUnitExpression :: Parser Expression
pUnitExpression
    =   pAddress
    <|> pArithmetic
    <|> pBitwise
    <|> pComparison
    <|> pLogical
    <|> pIn
    <|> pIndexing
    <|> pReference
    <|> pInteger
    <|> pModule
    <|> pIdentifier
    <|> pPop
pAddress = try $ do
    a <- char '&' >> pIdentifier
    return $ Address a
pArithmetic = try $ do
    a <-    symbol "+"
        <|> symbol "-"
        <|> symbol "*"
        <|> symbol "/"
        <|> symbol "%"
    return $ Arithmetic a
pBitwise = try $ do
    a <-    symbol "<<"
        <|> symbol ">>"
        <|> symbol "~"
        <|> symbol "|"
        <|> symbol "&"
        <|> symbol "^"
    return $ Bitwise a
pChain = try $ do
    a <- pUnitExpression
    b <- pExpression
    return $ Chain a b
pComparison = try $ do
    a <-    symbol "=="
        <|> symbol "!="
        <|> symbol "<="
        <|> symbol ">="
        <|> symbol "<"
        <|> symbol ">"
    return $ Comparison a
pIdentifier = try $ do
    a <- ident
    return $ Identifier a
pIn = try $ do
    a <- pIdentifier
    _ <- symbol "::"
    b <- pExpression
    return $ In a b
pIndexing = try $ do
    a <- pIdentifier
    _ <- symbol "["
    b <- pExpression
    _ <- symbol "]"
    return $ Indexing a b
pInteger = try $ do
    a <- binary <|> octal <|> hexadecimal <|> decimal
    return $ Integer a
    where
        binary :: Parser Int
        binary = try $ do
            a <- char '0' >> char 'b' >> ident
            case readBin a of
                [(n, "")] -> return n
                _ -> empty
        octal :: Parser Int
        octal = try $ do
            a <- char '0' >> char 'o' >> ident
            case readOct a of
                [(n, "")] -> return n
                _ -> empty
        decimal :: Parser Int
        decimal = try $ do
            a <- ident
            case readDec a of
                [(n, "")] -> return n
                _ -> empty
        hexadecimal :: Parser Int
        hexadecimal = try $ do
            a <- char '0' >> char 'x' >> ident
            case readHex a of
                [(n, "")] -> return n
                _ -> empty
pLogical = try $ do
    a <-    symbol "!"
        <|> symbol "||"
        <|> symbol "&&"
    return $ Logical a
pModule = try $ do
    a <- pIdentifier
    _ <- symbol "."
    b <- pIdentifier
    return $ Module a b
pPop = try $ do
    _ <- symbol "("
    a <- pExpression
    _ <- symbol ")"
    return $ Pop a
pReference = try $ do
    a <- char '*' >> pIdentifier
    return $ Reference a

pType :: Parser Type
pType
    =   pArray
    <|> pU1
    <|> pU2
    <|> pU4
    <|> pU8
pUnitType :: Parser Type
pUnitType
    =   pU1
    <|> pU2
    <|> pU4
    <|> pU8
pU1 = try $ do
    _ <- symbol "u1"
    return U1
pU2 = try $ do
    _ <- symbol "u2"
    return U1
pU4 = try $ do
    _ <- symbol "u4"
    return U1
pU8 = try $ do
    _ <- symbol "u8"
    return U1
pArray = try $ do
    a <- pUnitType
    _ <- symbol "["
    b <- pExpression
    _ <- symbol "]"
    return $ Array a b