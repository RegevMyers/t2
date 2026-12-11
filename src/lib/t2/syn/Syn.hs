module Syn (
    Expression(..),
    BinopType(..),
    BinopPower,
    BinopAssociativity(..),
    Binop(..),
    syn
) where

import Internal.Ast as Ast (Expression(..), BinopType(..), BinopPower, BinopAssociativity(..), Binop(..))
import Internal.Parsers
import Internal.Parser as Parser (Parser(runParser))

import Lex (Token)

import Data.Text (Text, pack)

syn :: [Token] -> Either Text [Expression]
syn tokens = case runParser parseExpressions tokens of
    Right (expressions, []) -> Right expressions
    Right (_, rest)         -> Left $ "Could not parse: " <> (pack . show) rest
    Left error              -> Left error
