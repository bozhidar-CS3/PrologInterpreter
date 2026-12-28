module Parser where
-- като импортваме модул трябва да е със същото име като файла.
import Syntax
import Syntax (Identifier, Term (NestedTerm))
import Data.Bool (Bool(True, False))
import Distribution.Simple.Utils (xargs)
import Control.Monad.ST.Lazy (strictToLazyST)
import Data.String (String)

--module Syntax where

-- type Identifier = String
-- type VarName = String

-- data Term = Const Identifier |Var VarName | NestedTerm [Term]
--     deriving (Show, Eq)

-- data Atom = Atom Identifier [Term]

-- data Clause = Fact Atom | Rule Atom [Atom]

-- type Program = [Clause]

checkForLowCaseLetter :: Char -> Bool
checkForLowCaseLetter symb = (symb >= 'a' && symb <= 'z')

checkForHighCaseLetter :: Char -> Bool
checkForHighCaseLetter symb = (symb >= 'A' && symb <= 'Z')

checkForValidSymb :: Char -> Bool
checkForValidSymb chr = (checkForLowCaseLetter chr) || ('0' <= chr &&'9' >= chr ) || (checkForHighCaseLetter chr)

checkAllSymbols :: String -> Bool
checkAllSymbols []     = True
checkAllSymbols [x]    = checkForValidSymb x
checkAllSymbols (x:xs) = (checkForValidSymb x) && (checkAllSymbols xs)

isIdentifierValid :: Identifier -> Bool
isIdentifierValid []    = False
isIdentifierValid ident = checkForLowCaseLetter (head ident) && checkAllSymbols (tail ident)
    
isAValidToken :: String -> Bool
isAValidToken []  = False
isAValidToken [x] = False
isAValidToken _   = True


tokenize :: String -> [String]
tokenize str = helper str ""
    where
        helper :: String -> String -> [String]
        helper [] ""      = []
        helper [] curr    = [curr]
        helper (x:xs) curr
            | x == '.' = 
                if null curr then "." : helper xs "" 
                else curr : "." : helper xs ""
            |otherwise = helper xs (curr ++ [x])



isVariableValid :: VarName -> Bool
isVariableValid []  = False
isVariableValid str = checkForHighCaseLetter (head str) && checkAllSymbols (tail str)

--checkCommas :: String -> Bool


isTermValid :: String -> Bool
isTermValid str = case str of
    ""      -> False
    (x:xs) | checkForLowCaseLetter(x) -> isIdentifierValid (x:xs)
           | checkForHighCaseLetter(x) -> isIdentifierValid (x:xs)
           | x == '('       -> isTermValid xs
           |otherwise       -> False
--data Term = Const Identifier |Var VarName | NestedTerm [Term]

