{-# LANGUAGE OverloadedStrings #-}

module Internal.Parsers (
    parseExpressions
) where

import Internal.Ast as Ast
import Internal.Parser (Parser(..))
import Internal.Guards

import Lex (Token)
import qualified Lex as Tok (Token(..), ParenType(..))

import Utils.Alternative (try)
import Utils.Function ((<&>))

import Data.Text as Text (Text, pack, unpack)
import Control.Applicative (many, (<|>))

parseExpressions :: Parser [Expression]
parseExpressions = Parser $ parse
    where
        parse [] = pure ([], [])
        parse tokens = runParser (parseFullExpression <&> (:) <*> parseExpressions) tokens

parseFullExpression :: Parser Expression
parseFullExpression = do
    guardNotEmpty
    parseExpression <* parseExpressionEnd

parseExpression :: Parser Expression
parseExpression = do
    guardNotEmpty
    (parseBinaryExpression 0 <|> parseTerm)

parseExpressionEnd :: Parser ()
parseExpressionEnd = parseTokensRep [Tok.Newline, Tok.Eof]

parseTerm :: Parser Expression
parseTerm = do
    guardNotEmpty
    parseInteger <|> parseParens

parseInteger :: Parser Expression
parseInteger = do
    guardNotEmpty
    Parser $ parse
    where
        parse (Tok.Integer integerAsText : rest) =
            pure (Ast.Integer $ readInteger integerAsText, rest)
            where
                readInteger text = (read . Text.unpack) text
        parse (first : _) = Left $ "Failed to parse integer from " <> (pack . show) first
        parse _ = Left $ "Failed to parse integer from nothing"

parseParens :: Parser Expression
parseParens = do
    guardCount (>= 3)
    parseToken (Tok.Paren Tok.Left) *> parseExpression <* parseToken (Tok.Paren Tok.Right)

parseBinaryExpression :: BinopPower -> Parser Expression
parseBinaryExpression minPower = do
    guardNotEmpty
    parseTerm >>= try (addBinaryExpressionTail minPower)

addBinaryExpressionTail :: BinopPower -> Expression -> Parser Expression
addBinaryExpressionTail minPower lhs = do
    (op@(Ast.Binop _ power associativity), rhs) <- parseBinaryExpressionTail minPower
    let binexpr = Ast.Binexpr op lhs rhs
    case associativity of
        LeftAssociative -> try (addBinaryExpressionTail power) binexpr
        _               -> pure binexpr

parseBinaryExpressionTail :: BinopPower -> Parser (Binop, Expression)
parseBinaryExpressionTail minPower = do
    guardCount (>= 2)
    op@(Ast.Binop _ power associativity) <- parseBinaryOperator
    guard $ power >= minPower
    rhs <- parseRhs power associativity
    return (op, rhs)
    where
        parseRhs power associativity = case associativity of
            LeftAssociative  -> parseBinaryExpression $ power + 1
            RightAssociative -> parseBinaryExpression power
            Unassociative    -> parseTerm

parseBinaryOperator :: Parser Binop
parseBinaryOperator = do
    guardNotEmpty
    Parser $ \case
        (Tok.Binop op : rest) -> maybe (Left "Binop lookup failed") Right $ (, rest) <$> lookup op opTable 
        (token:_)             -> Left $ "Could not parse binary operator from " <> (pack . show) token
        _                     -> Left $ "Failed to parse binary operator from nothing"

opTable :: [(Text, Ast.Binop)]
opTable = [
        ("+", Ast.Binop Plus   1 LeftAssociative),
        ("-", Ast.Binop Minus  1 LeftAssociative),
        ("*", Ast.Binop Times  2 LeftAssociative),
        ("/", Ast.Binop Divide 2 LeftAssociative),
        ("^", Ast.Binop Exp    3 RightAssociative)
    ]

-- | Parses token
parseToken
    :: Token     -- ^ Token
    -> Parser () -- ^ Parser that parses @()@ on success
parseToken token = do
    guardNotEmpty
    Parser $ parse
    where
        parse (token':rest) = if token' == token
            then pure ((), rest)
            else Left $ "Failed to parse token " <> (pack . show) token <> " from " <> (pack . show) token'
        parse _ = Left $ "Failed to parse " <> (pack . show) token <> " from nothing"

-- | Parses a token zero or more times
parseTokenRep
    :: Token     -- ^ Token that is parsable
    -> Parser () -- ^ Parser that parses @()@, always suceeds
parseTokenRep t = Parser $ \tokens -> case break (/=t) tokens of
    (_, rest) -> pure ((), rest)

-- | Parses zero or more tokens
parseTokensRep
    :: [Token]   -- ^ List of tokens that are parsable
    -> Parser () -- ^ Parser that parses @()@, always succeeds
parseTokensRep ts = Parser $ \tokens -> case break (not . (flip elem) ts) tokens of
    (_, rest) -> pure ((), rest)

