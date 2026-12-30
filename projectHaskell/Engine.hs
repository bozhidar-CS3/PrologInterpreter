module Engine where
import Syntax
import Parser



-- data Atom = Atom Identifier [Term]
--     deriving (Eq, Show)
doesVarExistInTerm :: VarName -> Term -> Bool
doesVarExistInTerm _ (Const _)      = False
doesVarExistInTerm var (Var var2)   = var == var2
doesVarExistInTerm _   (NestedTerm [])     = False
doesVarExistInTerm var (NestedTerm (x:xs)) = doesVarExistInTerm var x || doesVarExistInTerm var (NestedTerm xs)

replaceInTerm :: VarName -> Term -> Term -> Term
replaceInTerm _ _ (Const c)          = Const c
replaceInTerm x y (Var v)            = if v == x then y else Var v
replaceInTerm x y (NestedTerm terms) = NestedTerm (map (replaceInTerm x y) terms)

replaceVarWithSmth :: (VarName, Term) -> [(Term, Term)] -> [(Term, Term)]
replaceVarWithSmth (x, y) list =
    map (\(x1, y1) -> (replaceInTerm x y x1, replaceInTerm x y y1)) list

unifyTerms :: [(Term, Term)] -> Maybe[(VarName, Term)]
unifyTerms [] = Just []
unifyTerms ((Const x, Const y):rest)
    | x == y    = unifyTerms rest
    | otherwise = Nothing
unifyTerms ((Var x, y):rest)
    |Var x == y             = unifyTerms rest
    |doesVarExistInTerm x y = Nothing
    |otherwise = do
       restOfTerms <- (unifyTerms (replaceVarWithSmth (x, y) rest))
       Just ((x,y):restOfTerms)
unifyTerms ((x, Var y): rest) = unifyTerms((Var y, x) : rest)
unifyTerms ((NestedTerm x, NestedTerm y):rest)
    |length x == length y = unifyTerms (zip x y ++ rest)
    |otherwise            = Nothing
unifyTerms _ = Nothing

unifiAtoms :: Atom -> Atom -> Maybe [(VarName, Term)]
unifiAtoms (Atom ident1 terms1) (Atom ident2 terms2)
    |(ident1 == ident2 && length terms1 == length terms2) = unifyTerms(zip terms1 terms2)
    |otherwise = Nothing

unifyTests :: [(String, Atom, Atom, Maybe [(VarName, Term)])]
unifyTests =
  [ ("identical consts",
      Atom "human" [Const "socrates"],
      Atom "human" [Const "socrates"],
      Just [])

  , ("var = const",
      Atom "parent" [Const "ivan", Var "X"],
      Atom "parent" [Const "ivan", Const "maria"],
      Just [("X", Const "maria")])

  , ("const = var (reversed)",
      Atom "parent" [Const "ivan", Const "maria"],
      Atom "parent" [Const "ivan", Var "X"],
      Just [("X", Const "maria")])

  , ("same var X = X",
      Atom "p" [Var "X"],
      Atom "p" [Var "X"],
      Just [])

  , ("equal(X, X) with equal(a, a)",
      Atom "equal" [Var "X", Var "X"],
      Atom "equal" [Const "a", Const "a"],
      Just [("X", Const "a")])

  , ("equal(X, X) with equal(a, b) -> FAIL",
      Atom "equal" [Var "X", Var "X"],
      Atom "equal" [Const "a", Const "b"],
      Nothing)

  , ("nested tuples",
      Atom "born" [Var "X", NestedTerm [Var "Y", Const "may"]],
      Atom "born" [Const "ivan", NestedTerm [Const "d15", Var "Z"]],
      Just [("X", Const "ivan"), ("Y", Const "d15"), ("Z", Const "may")])

  , ("different predicate names -> FAIL",
      Atom "parent" [Const "ivan"],
      Atom "likes"  [Const "ivan"],
      Nothing)

  , ("different number of args -> FAIL",
      Atom "p" [Const "a"],
      Atom "p" [Const "a", Const "b"],
      Nothing)

  , ("different tuple lengths -> FAIL",
      Atom "p" [NestedTerm [Const "a", Const "b"]],
      Atom "p" [NestedTerm [Const "a", Const "b", Const "c"]],
      Nothing)

  , ("occurs check X = (a, X) -> FAIL",
      Atom "p" [Var "X"],
      Atom "p" [NestedTerm [Const "a", Var "X"]],
      Nothing)

  , ("const vs nested -> FAIL",
      Atom "p" [Const "a"],
      Atom "p" [NestedTerm [Const "a"]],
      Nothing)
  ]
runUnifyTests :: IO ()
runUnifyTests = mapM_ check unifyTests
  where
    check (name, a1, a2, expected) =
      let actual = (unifiAtoms a1 a2)
      in if actual == expected
         then putStrLn $ "[PASS] " ++ name
         else putStrLn $ "[FAIL] " ++ name ++ "\n  expected: " ++ show expected ++ "\n  actual:   " ++ show actual
                        
                        
                        
                        
                        
                        
                --цели          субституции         



editTermsName :: Int -> [Term] -> [Term]
editTermsName _ []                    = []
editTermsName cnt ((Const x):xs)        = Const x : (editTermsName cnt xs)
editTermsName cnt ((Var x):xs)        = (Var (x ++ "_" ++ show(cnt))):(editTermsName cnt xs)
editTermsName cnt (NestedTerm x:xs) = NestedTerm (editTermsName cnt x) : (editTermsName cnt xs)

editAtomName :: Int -> Atom -> Atom
editAtomName cnt (Atom ident terms) = Atom ident (editTermsName cnt terms)

editAtom :: (VarName, Term) -> Atom -> Atom
editAtom (v, t) (Atom ident terms) = Atom ident (map (replaceInTerm v t) terms)

editGoals :: [(VarName, Term)] -> [Atom] -> [Atom]
editGoals []     goals = goals
editGoals (x:xs) goals = editGoals xs (map (editAtom x) goals)


editClauseName :: Int -> Clause -> Clause
editClauseName cnt (Fact atom)       = Fact (editAtomName cnt atom)
editClauseName cnt (Rule atom atoms) = Rule (editAtomName cnt atom) (map (editAtomName cnt) atoms)
                            --goal   --subs
solve :: Program -> Program-> Int -> [Atom]-> [(VarName, Term)] -> [[(VarName, Term)]]
solve _ _ _ [] subs  = [subs]
solve _ [] _ _ _ = []
solve fullProgram (Fact atom:programRest) cnt goals@(goal:goalRest) subs = 
    case (unifiAtoms (editAtomName cnt atom) goal) of
        Nothing -> solve fullProgram programRest cnt goals subs
        Just result -> solve fullProgram fullProgram (cnt + 1) (editGoals result goalRest) (subs ++ result)
                       ++ solve fullProgram programRest cnt goals subs
solve fullProgram (Rule ruleHead ruleBody:programRest) cnt goals@(goal:goalRest) subs = 
        case unifiAtoms (editAtomName cnt ruleHead) goal of
            Nothing -> solve fullProgram programRest cnt goals subs
            Just result -> 
                let newGoals = editGoals result (map (editAtomName cnt) ruleBody ++ goalRest)
                in solve fullProgram fullProgram (cnt + 1) newGoals (subs ++ result)
                ++ solve fullProgram programRest cnt goals subs


--unifiAtoms :: Atom -> Atom -> Maybe [(VarName, Term)]

--replaceVarWithSmth :: (VarName, Term) -> [(Term, Term)] -> [(Term, Term)]
queryEngine :: Atom -> Program -> [[(VarName, Term)]]
queryEngine goal prog = solve prog prog 1 [goal] []


testProg :: Program
testProg =
  [ Fact (Atom "human" [Const "socrates"])
  , Fact (Atom "parent" [Const "ivan", Const "maria"])
  , Fact (Atom "parent" [Const "ivan", Const "petar"])
  , Fact (Atom "parent" [Const "maria", Const "georgi"])
  , Fact (Atom "born" [Const "ivan", NestedTerm [Const "d15", Const "may", Const "y1990"]])
  , Fact (Atom "born" [Const "maria", NestedTerm [Const "d20", Const "may", Const "y2000"]])
  , Rule (Atom "mortal" [Var "X"])
         [Atom "human" [Var "X"]]
  , Rule (Atom "grandparent" [Var "X", Var "Z"])
         [Atom "parent" [Var "X", Var "Y"], Atom "parent" [Var "Y", Var "Z"]]
  , Rule (Atom "ancestor" [Var "X", Var "Y"])
         [Atom "parent" [Var "X", Var "Y"]]
  , Rule (Atom "ancestor" [Var "X", Var "Z"])
         [Atom "parent" [Var "X", Var "Y"], Atom "ancestor" [Var "Y", Var "Z"]]
  ]

-- Програма с безкрайно много решения: num(z). num(s(X)) :- num(X). (с кортеж вместо s)
infProg :: Program
infProg =
  [ Fact (Atom "num" [Const "zero"])
  , Rule (Atom "num" [NestedTerm [Const "s", Var "X"]])
         [Atom "num" [Var "X"]]
  ]

runSolveTests :: IO ()
runSolveTests = do
  let showTest name prog query expectedCount = do
        let sols = queryEngine query prog
            status = if length sols == expectedCount then "[PASS]" else "[FAIL]"
        putStrLn $ status ++ " " ++ name ++ " (solutions: " ++ show (length sols) ++ ")"
        mapM_ (\s -> putStrLn $ "   " ++ show s) sols

  showTest "human(socrates) -> true"           testProg (Atom "human" [Const "socrates"]) 1
  showTest "human(plato) -> false"             testProg (Atom "human" [Const "plato"]) 0
  showTest "parent(ivan, X) -> 2 solutions"    testProg (Atom "parent" [Const "ivan", Var "X"]) 2
  showTest "mortal(socrates) -> true"          testProg (Atom "mortal" [Const "socrates"]) 1
  showTest "mortal(X) -> socrates"             testProg (Atom "mortal" [Var "X"]) 1
  showTest "grandparent(ivan, Who) -> georgi"  testProg (Atom "grandparent" [Const "ivan", Var "Who"]) 1
  showTest "ancestor(ivan, Who) -> 3 sols"     testProg (Atom "ancestor" [Const "ivan", Var "Who"]) 3
  showTest "born(Who, (Day, may, Year)) -> 2"  testProg (Atom "born" [Var "Who", NestedTerm [Var "Day", Const "may", Var "Year"]]) 2

  putStrLn "=== Infinite test (take 3) ==="
  let first3 = take 3 (queryEngine (Atom "num" [Var "X"]) infProg)
  putStrLn $ (if length first3 == 3 then "[PASS]" else "[FAIL]") ++ " infinite num(X)"
  mapM_ (\s -> putStrLn $ "   " ++ show s) first3
