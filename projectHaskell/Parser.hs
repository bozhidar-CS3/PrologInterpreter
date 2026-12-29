module Parser where
-- като импортваме модул трябва да е със същото име като файла.
import Syntax
import Syntax (Identifier, Term (NestedTerm))
import Control.Monad.Trans.Cont (reset)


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


tokenize :: Char -> String -> [String]
tokenize symb str = helper str ""
    where
        helper :: String -> String -> [String]
        helper  [] ""      = []
        helper  [] curr    = [curr]
        helper  (x:xs) curr
            | x == symb = 
                if null curr then [symb] : helper xs "" 
                else (curr ++ [symb]) : helper xs ""
            |otherwise = helper xs (curr ++ [x])



isVariableValid :: VarName -> Bool
isVariableValid []  = False
isVariableValid str = checkForHighCaseLetter (head str) && checkAllSymbols (tail str)

--checkCommas :: String -> Bool
-- checkForMoreNestedTerms :: String -> Bool
-- checkForMoreNestedTerms []    = False
-- checkForMoreNestedTerms [x]   = False
-- checkForMoreNestedTerms(x:xs) = x == '(' || checkForMoreNestedTerms xs 

countBrackets :: String -> Int
countBrackets []  = 0
countBrackets (x:xs)
    |x == '('  = 1 + (countBrackets xs)
    |x == ')'  = -1 + (countBrackets xs)
    |otherwise = (countBrackets xs)


isNestedTermValid :: String -> Bool
isNestedTermValid str = countBrackets str == 0

fillBrackets :: String -> String
fillBrackets str = helper str ""
    where
        helper [] res = res
        helper (x:xs) res
            |x == '(' && null res = helper xs "("
            |x == ')' && null res = ")"
            |x == '('  = helper xs ('(':res)
            |x == ')'  = helper xs (tail res)
            |otherwise = helper xs res


checkCommas :: String -> Bool
checkCommas str = null (filter (\t -> head t == ',') tokens) && last (last tokens) /= ','
    where
        tokens = tokenize ',' str
   

isTermValid :: String -> Bool
isTermValid str = case str of
    ""      -> False
    (x:xs) | checkForLowCaseLetter(x) -> isIdentifierValid (x:xs)
           | checkForHighCaseLetter(x) -> isIdentifierValid (x:xs)
           | x == '('       -> isTermValid xs
           |otherwise       -> False

--data Term = Const Identifier |Var VarName | NestedTerm [Term]
skipSpaces :: String -> String
skipSpaces = dropWhile (\c -> c == ' ' || c == '\t' || c == '\n' || c == '\r')
--data Term = Const Identifier |Var VarName | NestedTerm [xTerm]

-- type Identifier = String
-- type VarName = String

-- data Term = Const Identifier |Var VarName | NestedTerm [Term]

nestedTermCase :: String -> Either String ([Term], String)
nestedTermCase token = do
    (term1,restOfToken) <- myParseTerm(token)
    case skipSpaces restOfToken of
        "" -> Left "Unclosed parenthesis!"
        (x:xs)
            |x == ','  -> do
                (term2,restOfToken2) <- (nestedTermCase xs)
                Right(term1 : term2,restOfToken2)
            |x == ')'  -> Right ([term1], xs)
            |otherwise -> Left "Incorrect term!"
 

myParseTerm :: String -> Either String (Term, String)
myParseTerm token = case skipSpaces token of
    ""     -> Left ("Not a term! ")
    (x:xs)
        |checkForLowCaseLetter x -> 
            let (restOfIdentifier, restOfToken) = span checkForValidSymb xs
            in Right (Const (x:restOfIdentifier), restOfToken)
        |checkForHighCaseLetter x -> 
            let (restOfVariable, restOfToken) = span checkForValidSymb xs
            in Right (Var (x:restOfVariable), restOfToken)
        |x == '(' -> do
            (terms, restOfToken) <- (nestedTermCase xs)
            Right ((NestedTerm terms), restOfToken)
        |otherwise -> Left ("Unexpected character: " ++ [x])


-- дай ми тестове за функция, която парсва термовете според оказаните условия. за всички слуачй, за да съм сигурен, че работи 

-- Ето готов автоматичен тест с твоите имена (myParseTerm, Const, Var, NestedTerm). Само се увери, че имаш deriving (Show, Eq) на data Term.

-- haskell
-- validTests :: [(String, Either String (Term, String))]
-- validTests =
--   [ -- Константи
--     ("a",                   Right (Const "a", ""))
--   , ("socrates",            Right (Const "socrates", ""))
--   , ("a1B2",                Right (Const "a1B2", ""))
--   , ("  ivan  ",            Right (Const "ivan", "  "))
--   , ("ivan, X).",           Right (Const "ivan", ", X)."))
--     -- Променливи
--   , ("X",                   Right (Var "X", ""))
--   , ("Parent",              Right (Var "Parent", ""))
--   , ("X1y2",                Right (Var "X1y2", ""))
--   , ("  Var1)",             Right (Var "Var1", ")"))
--     -- Кортежи: 1 елемент, няколко елемента, вложени, whitespace
--   , ("(a)",                 Right (NestedTerm [Const "a"], ""))
--   , ("(X)",                 Right (NestedTerm [Var "X"], ""))
--   , ("(a, b)",              Right (NestedTerm [Const "a", Const "b"], ""))
--   , ("(X, a, Y1)",          Right (NestedTerm [Var "X", Const "a", Var "Y1"], ""))
--   , ("((a))",               Right (NestedTerm [NestedTerm [Const "a"]], ""))
--   , ("(a, (X, b))",         Right (NestedTerm [Const "a", NestedTerm [Var "X", Const "b"]], ""))
--   , ("((X, Y), (a, (b)))",  Right (NestedTerm [NestedTerm [Var "X", Var "Y"], NestedTerm [Const "a", NestedTerm [Const "b"]]], ""))
--   , (" ( a , \n ( X , b ) ) ", Right (NestedTerm [Const "a", NestedTerm [Var "X", Const "b"]], " "))
--   , ("(a, b)).",            Right (NestedTerm [Const "a", Const "b"], ")."))
--   ]
-- invalidTests :: [String]
-- invalidTests =
--   [ ""           -- празен вход
--   , "   \n\t "   -- само whitespace
--   , "123"        -- започва с цифра
--   , "1a"         -- цифра + буква
--   , "_X"         -- започва с '_'
--   , ")"          -- само затваряща скоба
--   , ","          -- само запетая
--   , "()"         -- празни скоби
--   , "(   )"      -- празни скоби с интервали
--   , "(,a)"       -- водеща запетая
--   , "(a,)"       -- завършваща запетая
--   , "(a,,b)"     -- двойна запетая
--   , "(a b)"      -- липсваща запетая
--   , "(a, b"      -- незатворена скоба
--   , "((a, b)"    -- незатворена външна скоба
--   , "(a, (b, c)" -- незатворена вложена скоба
--   , "(a, 123)"   -- невалиден вътрешен терм
--   , "(a, _X)"    -- невалидна променлива вътре
--   , "(f(a))"     -- функтор вместо кортеж
--   , "(a_b)"      -- '_' вътре в идентификатор
--   ]
-- runTests :: IO ()
-- runTests = do
--   let checkValid (inp, expected) =
--         let actual = myParseTerm inp
--         in if actual == expected
--            then putStrLn $ "[PASS] " ++ show inp
--            else putStrLn $ "[FAIL] " ++ show inp ++ "\n  expected: " ++ show expected ++ "\n  actual:   " ++ show actual
--       checkInvalid inp =
--         case myParseTerm inp of
--           Left _  -> putStrLn $ "[PASS] invalid " ++ show inp
--           Right r -> putStrLn $ "[FAIL] invalid " ++ show inp ++ " -> unexpectedly parsed: " ++ show r
--   mapM_ checkValid validTests
--   mapM_ checkInvalid invalidTests

-- В GHCi просто напиши runTests — ако всичко е наред, ще видиш само [PASS].
validTests :: [(String, Either String (Term, String))]
validTests =
  [ -- Константи
    ("a",                   Right (Const "a", ""))
  , ("socrates",            Right (Const "socrates", ""))
  , ("a1B2",                Right (Const "a1B2", ""))
  , ("  ivan  ",            Right (Const "ivan", "  "))
  , ("ivan, X).",           Right (Const "ivan", ", X)."))

    -- Променливи
  , ("X",                   Right (Var "X", ""))
  , ("Parent",              Right (Var "Parent", ""))
  , ("X1y2",                Right (Var "X1y2", ""))
  , ("  Var1)",             Right (Var "Var1", ")"))

    -- Кортежи: 1 елемент, няколко елемента, вложени, whitespace
  , ("(a)",                 Right (NestedTerm [Const "a"], ""))
  , ("(X)",                 Right (NestedTerm [Var "X"], ""))
  , ("(a, b)",              Right (NestedTerm [Const "a", Const "b"], ""))
  , ("(X, a, Y1)",          Right (NestedTerm [Var "X", Const "a", Var "Y1"], ""))
  , ("((a))",               Right (NestedTerm [NestedTerm [Const "a"]], ""))
  , ("(a, (X, b))",         Right (NestedTerm [Const "a", NestedTerm [Var "X", Const "b"]], ""))
  , ("((X, Y), (a, (b)))",  Right (NestedTerm [NestedTerm [Var "X", Var "Y"], NestedTerm [Const "a", NestedTerm [Const "b"]]], ""))
  , (" ( a , \n ( X , b ) ) ", Right (NestedTerm [Const "a", NestedTerm [Var "X", Const "b"]], " "))
  , ("(a, b)).",            Right (NestedTerm [Const "a", Const "b"], ")."))
  ]

invalidTests :: [String]
invalidTests =
  [ ""           -- празен вход
  , "   \n\t "   -- само whitespace
  , "123"        -- започва с цифра
  , "1a"         -- цифра + буква
  , "_X"         -- започва с '_'
  , ")"          -- само затваряща скоба
  , ","          -- само запетая
  , "()"         -- празни скоби
  , "(   )"      -- празни скоби с интервали
  , "(,a)"       -- водеща запетая
  , "(a,)"       -- завършваща запетая
  , "(a,,b)"     -- двойна запетая
  , "(a b)"      -- липсваща запетая
  , "(a, b"      -- незатворена скоба
  , "((a, b)"    -- незатворена външна скоба
  , "(a, (b, c)" -- незатворена вложена скоба
  , "(a, 123)"   -- невалиден вътрешен терм
  , "(a, _X)"    -- невалидна променлива вътре
  , "(f(a))"     -- функтор вместо кортеж
  , "(a_b)"      -- '_' вътре в идентификатор
  ]

runTests :: IO ()
runTests = do
  let checkValid (inp, expected) =
        let actual = myParseTerm inp
        in if actual == expected
           then putStrLn $ "[PASS] " ++ show inp
           else putStrLn $ "[FAIL] " ++ show inp ++ "\n  expected: " ++ show expected ++ "\n  actual:   " ++ show actual

      checkInvalid inp =
        case myParseTerm inp of
          Left _  -> putStrLn $ "[PASS] invalid " ++ show inp
          Right r -> putStrLn $ "[FAIL] invalid " ++ show inp ++ " -> unexpectedly parsed: " ++ show r

  mapM_ checkValid validTests
  mapM_ checkInvalid invalidTests

