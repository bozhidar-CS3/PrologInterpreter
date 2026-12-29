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


unifyTerms :: [Term] -> [Term] -> [(Variable, Term)]
unifyTerms [] []         = []
unifyTerms (x:xs) (y:ys)
    |x == y = unifyTerms xs ys
    |Var x
unifiAtoms :: Atom -> Atom -> Maybe [(Variable, Term)]
unifiAtoms atom1@(ident1, terms1) atom2@(ident1, terms2)
    |ident1 /= ident2 = Nothing
    |length terms1 /= length term2 = Nothing
    |