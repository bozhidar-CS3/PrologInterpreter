import Control.Monad
import System.Environment (getArgs)
import Data.List
import System.Directory (getAccessTime)
import Text.XHtml (content, reset)
import Data.Char (chr, isAsciiLower, isAsciiUpper, ord)
import System.IO (IOMode (ReadMode, WriteMode), hClose, hGetContents, hPutStr, openFile, withFile)
import Distribution.Simple.Utils (xargs)


verdict :: Int -> Int -> String
verdict x y 
    | x > y     = "More"
    | x < y     = "Less"
    | otherwise = "Equal"

finalMessage :: Int -> String
finalMessage n = "Guessed after " ++ show n ++" attempts!"

guessLoop :: Int -> Int -> IO ()
guessLoop n goal = do
    putStr "Enter a number: "
    x <- readLn
    putStrLn (verdict goal x)
    when (verdict goal x == "Equal") $ putStrLn (finalMessage n)
    unless (verdict goal x == "Equal") $ guessLoop (n + 1) goal

padLeft :: Int -> String -> String
padLeft n str = if n <= length str then str else padLeft n (" " ++ str)

tableRow :: Int -> Int -> String
tableRow n i = concatMap (\x -> " " ++ padLeft width (show ((i * x)))) [1..n]
    where width = length(show (n*n))

tableRows :: Int -> [String]
tableRows n = if n <= 0 then [] else [tableRow n x | x <- [1..n]] 

printTable :: Int -> IO ()
printTable n = mapM_  putStrLn (tableRows n)

printTable1:: Int -> IO ()
printTable1 n = forM_   (tableRows n) putStrLn

numberLines :: String -> String
numberLines "" = ""
numberLines str = "1: " ++ helper str 2
    where
        helper [] _     = ""
        helper [x] _    = [x]
        helper (x:y:xs) i 
            |x == '\n' = x : show i ++ ": " ++ helper (y: xs) (i + 1)
            |otherwise = x : helper (y:xs) i



interactNumberLines:: IO ()
interactNumberLines = do
    str <- getContents
    putStr (numberLines str)

wc :: String -> (Int, Int, Int)
wc str = ( length (lines str), length (words str), length str)

formatNums :: (Int, Int, Int) -> String
formatNums (x,y,z) = show x ++" " ++ show y ++ " " ++ show z

formatWc :: (Int, Int, Int) -> String -> String
formatWc nums str = formatNums nums ++ " " ++ str

addTriple :: (Int, Int, Int) -> (Int, Int, Int) ->(Int, Int, Int)
addTriple (a1,a2,a3) (b1,b2,b3) = (a1 + b1, a2 + b2, a3 + b3)

total :: [(Int, Int, Int)] -> (Int, Int, Int)
total nums = foldr addTriple (0,0,0) nums

wcFiles :: [FilePath] -> IO ()
wcFiles files = do
    counts <- forM files $ \file -> do
        content <- readFile file
        let c = wc content
        putStrLn (formatWc c file)
        return c
    if length files > 1
        then putStrLn (formatWc (total counts) "total")
        else return ()
    
grepLines :: String -> String -> [(Int, String)]
grepLines str text = filter (\(x,y) -> isInfixOf str y) (zip [1..] (lines text))

formatStr :: (Int, String) -> String
formatStr (x,y) = show x ++ ": " ++ y ++ "\n"

grepReport :: String -> String -> String
grepReport str text = (concatMap formatStr neshto) ++ " Matches: " ++ show(length neshto)
    where
      neshto = grepLines str text


-- main :: IO ()
-- main = do
--     args <- getArgs
--     case args of
--         [needle, file] -> do
--             content <- readFile file
--             putStr(grepReport needle content)
--         [needle] -> do
--             interact (grepReport needle)
--         _ -> putStrLn "Usage: runghc task07.hs <string> [file]"

shiftChar :: Int -> Char -> Char
shiftChar n c
  | isAsciiLower c = shiftFrom 'a'
  | isAsciiUpper c = shiftFrom 'A'
  | otherwise      = c
  where
    shiftFrom base = chr $ ord base + (ord c - ord base + n) `mod` 26

caesar :: Int -> String -> String
caesar n = map (shiftChar n)

-- Вариант 1: с openFile, hGetContents, hPutStr и hClose
encryptFile :: Int -> FilePath -> FilePath -> IO ()
encryptFile n src dst = do
    hIn  <- openFile src ReadMode
    content <- hGetContents hIn
    hOut <- openFile dst WriteMode
    hPutStr hOut (caesar n content)
    hClose hOut
    hClose hIn

-- Вариант 2: с withFile (по-безопасен — автоматично затваря файловете)
encryptFile' :: Int -> FilePath -> FilePath -> IO ()
encryptFile' n src dst =
    withFile src ReadMode $ \hIn -> do
        content <- hGetContents hIn
        withFile dst WriteMode $ \hOut ->
            hPutStr hOut (caesar n content)

-- Главна функция
-- main :: IO ()
-- main = do
--     args <- getArgs
--     case args of
--         [nStr, src, dst] -> do
--             let n = read nStr :: Int
--                 decrypted = dst ++ ".decrypted"
--             encryptFile n src dst
--             encryptFile (-n) dst decrypted
--             putStrLn $ "Готово: " ++ dst ++ " и " ++ decrypted
--         _ ->
--             putStrLn "Използване: runghc task08.hs <отместване> <входен файл> <изходен файл>"


type Name = String
type PointsWon = Int
type SetsLost = Int
type TennisPlayer = (Name, PointsWon, SetsLost)
type Tournament = (Name, [TennisPlayer])

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn delim (x:xs)
    | x == delim = "" : rest
    | otherwise  = (x : head rest) : tail rest
  where
    rest = splitOn delim xs

parseRow :: String -> (Name, TennisPlayer)
parseRow str =
    case splitOn ',' str of
        [name, country, rank, points] -> (name, (country, read rank, read points))
        _ -> error ("Invalid row: " ++ str)

-- getTournamentPlayers :: String -> String -> [(Name, TennisPlayer)]
-- getTournamentPlayers str tournament  =  filter (\x -> (fst x) == tournament) (map parseRow (lines str))

-- getPlayersFromTournament :: [(Name, TennisPlayer)]  -> [TennisPlayer]
-- getPlayersFromTournament src = [snd x| x <-  src]

-- getAllTournamets :: String -> [Name]
-- getAllTournamets str = nub $ map (\x -> head (splitOn ',' x)) (lines str)

-- parseSeason :: String -> [Tournament]
-- parseSeason str = zip torn ( map getPlayersFromTournament (map (getTournamentPlayers str) torn))
--     where torn = (getAllTournamets str)

parseSeason :: String -> [Tournament]
parseSeason str = [(t, [p | (name, p) <- rows, name == t]) | t <- tournaments]
  where
    rows = map parseRow (lines str)
    tournaments = nub (map fst rows)

formatRanking :: [(Name, Int)] -> [String]
formatRanking [] = []
formatRanking rows =
    [ padLeft rankWidth (show pos) ++ ". "
        ++ padRight nameWidth name ++ " "
        ++ padLeft ptsWidth (show pts)
    | (pos, (name, pts)) <- zip [1 ..] rows
    ]
  where
    rankWidth = length (show (length rows))
    nameWidth = maximum (map (length . fst) rows)
    ptsWidth  = maximum (map (length . show . snd) rows)

    padLeft :: Int -> String -> String
    padLeft width s = replicate (width - length s) ' ' ++ s

    padRight :: Int -> String -> String
    padRight width s = s ++ replicate (width - length s) ' '
    
