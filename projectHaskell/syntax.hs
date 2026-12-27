module Syntax where

type Identifier = String
type VarName = String

data Term = Const Identifier |Var VarName | NestedTerm [Term]
    deriving (Show, Eq)

data Atom = Atom Identifier [Term]

data Clause = Fact Atom | Rule Atom [Atom]

type Program = [Clause]