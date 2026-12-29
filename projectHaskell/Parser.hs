module Parser where
-- като импортваме модул трябва да е със същото име като файла.
import Syntax
import Syntax (Identifier, Term (NestedTerm), Atom (Atom), Clause (Fact))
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

-- getMeTerm :: Either Term -> Term
-- getMeTerm Right (Const ident) = (Const ident)
-- getMeTerm Right (Var var) = (Var var)
-- getMeTerm Right (NestedTerm terms) = (NestedTerm terms)

-- getMeIdentifierFromConstIdentifier :: Const Identifier -> Identifier
-- getMeIdentifierFromConstIdentifier (Const ident) = ident


--data Atom = Atom Identifier [Term]
parseAtom :: String -> Either String (Atom,String)
parseAtom token = do
    (result, restOfToken) <- myParseTerm token
    case result of
        (Const ident) -> do
            (result1, restOfToken2) <- myParseTerm restOfToken
            case result1 of  
                (NestedTerm terms) -> Right (Atom ident terms, restOfToken2)
                _ -> Left "Expected '(' after predicate name"
        _ -> Left "Expected predicate identifier (lowercase)"

validAtomTests :: [(String, Either String (Atom, String))]
validAtomTests =
  [ ("human(socrates)",                Right (Atom "human" [Const "socrates"], ""))
  , ("mortal(X)",                      Right (Atom "mortal" [Var "X"], ""))
  , ("parent(ivan, maria)",            Right (Atom "parent" [Const "ivan", Const "maria"], ""))
  , ("born(ivan, (d15, may, y1990))",  Right (Atom "born" [Const "ivan", NestedTerm [Const "d15", Const "may", Const "y1990"]], ""))
  , ("edge(A, (x1, y1), (x2, y2))",    Right (Atom "edge" [Var "A", NestedTerm [Const "x1", Const "y1"], NestedTerm [Const "x2", Const "y2"]], ""))
  , ("  p1A( X , a )  ",               Right (Atom "p1A" [Var "X", Const "a"], "  "))
  , ("parent(a, b).",                  Right (Atom "parent" [Const "a", Const "b"], "."))
  , ("p(X), q(X).",                    Right (Atom "p" [Var "X"], ", q(X)."))
  , ("p(X) :- q(X).",                  Right (Atom "p" [Var "X"], " :- q(X)."))
  ]

invalidAtomTests :: [String]
invalidAtomTests =
  [ ""                  -- празен вход
  , "   "               -- само whitespace
  , "rain"              -- липсват скоби (0-арен предикат)
  , "rain."             -- липсват скоби
  , "foo()"             -- празни скоби (0 аргумента)
  , "foo(   )"          -- празни скоби с интервали
  , "Parent(a, b)"      -- започва с главна буква
  , "X(a)"              -- променлива вместо идентификатор
  , "1pred(a)"          -- започва с цифра
  , "_pred(a)"          -- започва с '_'
  , "my_pred(a)"        -- '_' в името
  , "(a, b)"            -- липсва име на предикат
  , "p(,a)"             -- водеща запетая
  , "p(a,)"             -- завършваща запетая
  , "p(a,,b)"           -- двойна запетая
  , "p(a b)"            -- липсваща запетая
  , "p(a, b"            -- незатворена скоба
  , "p(123)"            -- невалиден терм
  , "p(f(a))"           -- функтор вътре в терм
  ]

runAtomTests :: IO ()
runAtomTests = do
  let checkValid (inp, expected) =
        let actual = parseAtom inp
        in if actual == expected
           then putStrLn $ "[PASS] " ++ show inp
           else putStrLn $ "[FAIL] " ++ show inp ++ "\n  expected: " ++ show expected ++ "\n  actual:   " ++ show actual

      checkInvalid inp =
        case parseAtom inp of
          Left _  -> putStrLn $ "[PASS] invalid " ++ show inp
          Right r -> putStrLn $ "[FAIL] invalid " ++ show inp ++ " -> unexpectedly parsed: " ++ show r

  mapM_ checkValid validAtomTests
  mapM_ checkInvalid invalidAtomTests
  
--   data Atom = Atom Identifier [Term]
--     deriving (Eq, Show)

-- data Clause = Fact Atom | Rule Atom [Atom]

parseRuleBody :: String -> Either String ([Atom], String)
parseRuleBody token = do
        (bodyRule, tokenRest) <- (parseAtom token)
        case skipSpaces tokenRest of
            "" -> Left "Unclosed rule!"
            (x:xs)
                |x == ',' -> do
                    (nextBodyRule, tokenRest2) <- parseRuleBody xs
                    Right ((bodyRule:nextBodyRule), tokenRest2)
                |x == '.' -> Right ([bodyRule],xs)
                |otherwise -> Left "Expected ',' or '.' in rule body!"


parseClause :: String -> Either String (Clause, String)
parseClause token = do
    (atom, tokenRest) <- parseAtom token
    case skipSpaces tokenRest of
        ('.':xs) -> Right (Fact atom ,xs)
        (':':'-':xs) -> do
                (rules, tokenRest2) <- parseRuleBody xs
                Right ((Rule atom rules), tokenRest2)
        _ -> Left "Expected '.' or ':-' after atom!"

--дай тестове
validClauseTests :: [(String, Either String (Clause, String))]
validClauseTests =
  [ -- Факти
    ("human(socrates).",
      Right (Fact (Atom "human" [Const "socrates"]), ""))
  , ("parent(ivan, maria).",
      Right (Fact (Atom "parent" [Const "ivan", Const "maria"]), ""))
  , ("equal(X, X).",
      Right (Fact (Atom "equal" [Var "X", Var "X"]), ""))
  , ("born(ivan, (d15, may, y1990)).",
      Right (Fact (Atom "born" [Const "ivan", NestedTerm [Const "d15", Const "may", Const "y1990"]]), ""))
  , ("  parent( a , b ) .  ",
      Right (Fact (Atom "parent" [Const "a", Const "b"]), "  "))
  , ("p(a). q(b).",
      Right (Fact (Atom "p" [Const "a"]), " q(b)."))

    -- Правила (с 1 атом, с няколко атома, на няколко реда, с кортежи)
  , ("mortal(X) :- human(X).",
      Right (Rule (Atom "mortal" [Var "X"]) [Atom "human" [Var "X"]], ""))
  , ("grandparent(X, Z) :- parent(X, Y), parent(Y, Z).",
      Right (Rule (Atom "grandparent" [Var "X", Var "Z"])
                  [Atom "parent" [Var "X", Var "Y"], Atom "parent" [Var "Y", Var "Z"]], ""))
  , ("grandparent(X, Z) :-\n    parent(X, Y),\n    parent(Y, Z).",
      Right (Rule (Atom "grandparent" [Var "X", Var "Z"])
                  [Atom "parent" [Var "X", Var "Y"], Atom "parent" [Var "Y", Var "Z"]], ""))
  , ("same(A, B) :- born(A, (D1, M)), born(B, (D2, M)).",
      Right (Rule (Atom "same" [Var "A", Var "B"])
                  [Atom "born" [Var "A", NestedTerm [Var "D1", Var "M"]],
                   Atom "born" [Var "B", NestedTerm [Var "D2", Var "M"]]], ""))
  , ("p(X) :- q(X). r(a).",
      Right (Rule (Atom "p" [Var "X"]) [Atom "q" [Var "X"]], " r(a)."))
  ]

invalidClauseTests :: [String]
invalidClauseTests =
  [ ""                              -- празен вход
  , "   "                           -- само whitespace
  , "."                             -- само точка
  , ":- p(a)."                      -- липсва глава на правилото
  , "human(socrates)"               -- липсва точка
  , "p(a):"                         -- непълен ':-'
  , "p(a) : - q(a)."                -- интервал вътре в ':-'
  , "p(a) :- ."                     -- празно тяло на правило
  , "p(a) :- q(a)"                  -- липсва точка на правилото
  , "p(a) :- q(a),."                -- завършваща запетая преди точка
  , "p(a) :- , q(a)."               -- водеща запетая
  , "p(a) :- q(a),, r(a)."          -- двойна запетая
  , "p(a) :- q(a) r(a)."            -- липсваща запетая между атомите
  , "p(a) :- q(a) :- r(a)."         -- вложено правило
  , "p(a), q(a)."                   -- два атома без ':-'
  , "Parent(a)."                    -- невалиден атом
  , "p(a) :- Q(a)."                 -- невалиден атом в тялото
  ]

runClauseTests :: IO ()
runClauseTests = do
  let checkValid (inp, expected) =
        let actual = parseClause inp
        in if actual == expected
           then putStrLn $ "[PASS] " ++ show inp
           else putStrLn $ "[FAIL] " ++ show inp ++ "\n  expected: " ++ show expected ++ "\n  actual:   " ++ show actual

      checkInvalid inp =
        case parseClause inp of
          Left _  -> putStrLn $ "[PASS] invalid " ++ show inp
          Right r -> putStrLn $ "[FAIL] invalid " ++ show inp ++ " -> unexpectedly parsed: " ++ show r

  mapM_ checkValid validClauseTests
  mapM_ checkInvalid invalidClauseTests

parseProgram :: String -> Either String [Clause]
parseProgram input = case skipSpaces input of
     ""   -> Right []
     rest -> do
        (clause, restAfterClause) <- parseClause rest
        clauses <- parseProgram restAfterClause
        Right (clause : clauses)

parseQuery :: String -> Either String Atom
parseQuery input = do
    (clause, rest) <- parseClause input
    case (clause, skipSpaces rest) of
        (Fact atom, "") -> Right atom
        (Rule _ _, _)   -> Left "Query cannot be a rule, expected a single atom."
        (_, _)          -> Left "Unexpected trailing characters after query."

validProgramTests :: [(String, Either String [Clause])]
validProgramTests =
  [ ("", Right [])
  , ("   \n\t  ", Right [])
  , ("human(socrates).\nmortal(X) :- human(X).",
      Right [ Fact (Atom "human" [Const "socrates"])
            , Rule (Atom "mortal" [Var "X"]) [Atom "human" [Var "X"]]
            ])
  , ("parent(a, b). parent(b, c).\ngrandparent(X, Z) :-\n    parent(X, Y),\n    parent(Y, Z).\n",
      Right [ Fact (Atom "parent" [Const "a", Const "b"])
            , Fact (Atom "parent" [Const "b", Const "c"])
            , Rule (Atom "grandparent" [Var "X", Var "Z"])
                   [Atom "parent" [Var "X", Var "Y"], Atom "parent" [Var "Y", Var "Z"]]
            ])
  ]

invalidProgramTests :: [String]
invalidProgramTests =
  [ "human(socrates)"                          -- липсва точка
  , "human(socrates).\nmortal(X) :- human(X)"  -- липсва точка на 2-рия ред
  , "p(a). . q(b)."                            -- излишна точка между клаузи
  , "p(a). garbage"                            -- боклук в края на файла
  ]

validQueryTests :: [(String, Either String Atom)]
validQueryTests =
  [ ("mortal(socrates).",                Right (Atom "mortal" [Const "socrates"]))
  , ("  grandparent(ivan, X) .  ",       Right (Atom "grandparent" [Const "ivan", Var "X"]))
  , ("born(Who, (Day, may, Year)).",     Right (Atom "born" [Var "Who", NestedTerm [Var "Day", Const "may", Var "Year"]]))
  ]

invalidQueryTests :: [String]
invalidQueryTests =
  [ ""
  , "mortal(socrates)"               -- липсва точка
  , "mortal(X) :- human(X)."         -- правило вместо въпрос
  , "p(a). q(b)."                    -- два въпроса наведнъж
  , "p(a). extra"                    -- излишен текст след точката
  ]

runProgramAndQueryTests :: IO ()
runProgramAndQueryTests = do
  let checkEq label fn (inp, expected) =
        let actual = fn inp
        in if actual == expected
           then putStrLn $ "[PASS] " ++ label ++ " " ++ show inp
           else putStrLn $ "[FAIL] " ++ label ++ " " ++ show inp ++ "\n  expected: " ++ show expected ++ "\n  actual:   " ++ show actual

      checkErr label fn inp =
        case fn inp of
          Left _  -> putStrLn $ "[PASS] invalid " ++ label ++ " " ++ show inp
          Right r -> putStrLn $ "[FAIL] invalid " ++ label ++ " " ++ show inp ++ " -> unexpectedly parsed: " ++ show r

  mapM_ (checkEq  "prog"  parseProgram) validProgramTests
  mapM_ (checkErr "prog"  parseProgram) invalidProgramTests
  mapM_ (checkEq  "query" parseQuery)   validQueryTests
  mapM_ (checkErr "query" parseQuery)   invalidQueryTests