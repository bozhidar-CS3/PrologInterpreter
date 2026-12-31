module Main where
import Syntax
import Parser
import Engine
import Data.List    
import System.IO


extractVarsFromTerm :: Term -> [VarName]
extractVarsFromTerm (Const _)          = []
extractVarsFromTerm (Var var)          = [var]
extractVarsFromTerm (NestedTerm terms) = concatMap extractVarsFromTerm terms

extractVars :: Atom -> [VarName]
extractVars (Atom _ terms) = nub (concatMap extractVarsFromTerm terms)
    
resolveTerm :: [(VarName, Term)] -> Term -> Term
resolveTerm _ (Const ident) = Const ident
resolveTerm subs (Var var)          = case lookup var subs of
    Just val -> if val == Var var then Var var else resolveTerm subs val
    Nothing  -> Var var
resolveTerm subs (NestedTerm terms) = NestedTerm (map (resolveTerm subs) terms)
    
prettyTerm :: Term -> String
prettyTerm (Const ident)      = ident
prettyTerm (Var var)          = var
prettyTerm (NestedTerm terms) = "(" ++ intercalate ", " (map prettyTerm terms) ++ ")"

formatSolution :: [VarName] -> [(VarName, Term)] -> String
formatSolution vars subs =
    intercalate ", " (map (\v -> v ++ " = " ++ prettyTerm (resolveTerm subs (Var v))) vars)


showSolutions :: [VarName] -> [[(VarName, Term)]] -> IO ()
showSolutions _ [] = putStrLn "false."
showSolutions [] _ = putStrLn "true."
showSolutions vars (s : rest) = do
    putStr (formatSolution vars s ++ " ")
    cmd <- getLine
    if cmd == ";"
        then showSolutions vars rest
        else return ()
    
loadFile :: FilePath -> IO String 
loadFile path = readFile path

repl :: Program -> IO ()
repl prog = do
    putStr "?- "
    line <- getLine
    if line == "exit" || line == "quit"
        then putStrLn "Bye!"
        else do
            case parseQuery line of
                Left err    -> putStrLn ("Syntax error: " ++ err)
                Right query -> showSolutions (extractVars query) (queryEngine query prog)
            repl prog

main :: IO ()
main = do
    hSetBuffering stdout NoBuffering
    putStr "Enter Prolog file path: "
    path <- getLine
    content <- readFile path
    case parseProgram content of
        Left err   -> putStrLn ("Parse error: " ++ err)
        Right prog -> do
            putStrLn ("Loaded " ++ show (length prog) ++ " clauses. Type 'exit' to quit.")
            repl prog