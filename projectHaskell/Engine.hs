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