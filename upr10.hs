import Data.List (delete)
import Data.Char (toUpper)     
import Distribution.Simple.Install (install)
import Data.STRef (STRef)
import GHC.Internal.RTS.Flags (getParFlags)
import Data.Binary.Builder (putInt16be)
import Control.Concurrent.STM (check)
import Text.PrettyPrint (TextDetails(Str))
import Data.Time (TimeLocale(time12Fmt))
data Shape a = Circle a | Rectangle a a | Triangle a a a | Cylinder a a
    deriving Eq

instance Show a => Show (Shape a) where 
    show (Circle r) = "The radius is: " ++  show r
    show (Rectangle l w) = "Rectangle " ++ show l ++ " x " ++ show w
    show (Triangle a b c) = "Triangle: " ++show a ++ " " ++ show b ++ " " ++ show c
    show (Cylinder a b) = "Cylinder " ++ show a ++ " " ++ show b

perimeter :: Floating a => Shape a -> a
perimeter (Circle r)       = 2 * pi * r
perimeter (Rectangle l w)  = 2 * (l + w)
perimeter (Triangle a b c) = a + b + c
perimeter (Cylinder r h)   = 4 * r + 2 * h

area :: Floating a => Shape a -> a
area (Circle r)       = pi * r * r
area (Rectangle l w)  = l * w
area (Triangle a b c) = let p = (a + b + c) / 2 in sqrt (p * (p - a) * (p - b) * (p - c))
area (Cylinder r h)   = 2 * pi * r * h + 2 * pi * r * r

isRound :: Shape a -> Bool
isRound (Circle _)   = True
isRound (Cylinder _ _) = True
isRound _            = False

is2D :: Shape a -> Bool
is2D (Cylinder _ _) = False
is2D _              = True

roundTwoDig :: RealFrac a => a -> a
roundTwoDig x = fromInteger (round (x * 100)) / 100

getAreas :: (Floating a, RealFrac a) => [Shape a] -> [a]
getAreas shapes = map (roundTwoDig . area) shapes

--за списъци се ползва maximum не макс
maxArea :: (Floating a, RealFrac a) => [Shape a] -> a
maxArea shapes = maximum (getAreas shapes)

-- data Point a = Point2D a a| Point3D a a a
--     deriving (Eq, Show)


-- showPoint :: Show a => Point a -> String
-- showPoint (Point2D x y)   = show (x, y)
-- showPoint (Point3D x y z) = show (x, y, z)

-- getPoints :: Eq b => (a -> b) -> (a -> b) -> [Point a] -> [Point a]
-- getPoints f g points = [Point2D x y | Point2D x y <- points, f x  == g y]  

-- distance :: Point Double -> Point Double ->  Double
-- distance (Point2D x1 y1) (Point2D x2 y2)       =  (roundTwoDig(sqrt(((x2 - x1) ^ 2) + ((y2 - y1) ^2))))
-- distance (Point3D x1 y1 z1) (Point3D x2 y2 z2) =  (roundTwoDig(sqrt(((x2 - x1) ^ 2) + ((y2 - y1) ^2) + ((z2 - z1) ^2))))

-- closestTo :: Point Double -> [Point Double] ->  [Point Double]
-- closestTo p1 points
--     | null validPoints = []
--     | otherwise        = filter (\p -> (distance p1 p) == Just minDistance) points
--   where
--     validPoints = [x | Just x <- map (distance p1) points]
--     minDistance = minimum validPoints

-- myComp :: (Double, Point Double, Point Double)
--        -> (Double, Point Double, Point Double)
--        -> (Double, Point Double, Point Double)
-- myComp t1@(d1, _, _) t2@(d2, _, _) = if d1 <= d2 then t1 else t2

-- getClosestDistance :: [Point Double] -> (Double, Point Double, Point Double)
-- getClosestDistance []   = error "meee"
-- getClosestDistance [_]  = error "meee"
-- getClosestDistance points = foldr1 myComp (pairs points)
--     where pairs []     = []
--           pairs (x:xs) = [((distance x y), x, y) | y <- xs] ++ (pairs xs)
      

data Team = RedBull | Ferrari | Mercedes | McLaren | AstonMartin
    deriving (Show, Eq, Ord, Enum, Bounded)

data Result = Finished Int | DNF | DSQ
    deriving (Show, Eq)

data Driver = Driver String Team
    deriving (Show, Eq)

race :: [(Driver, Result)]
race = [
    (Driver "Verstappen" RedBull, Finished 1),
    (Driver "Norris" McLaren, Finished 2),
    (Driver "Piastri" McLaren, Finished 3),
    (Driver "Russell" Mercedes, Finished 4),
    (Driver "Perez" RedBull, Finished 5),
    (Driver "Leclerc" Ferrari, Finished 6),
    (Driver "Sainz" Ferrari, Finished 8),
    (Driver "Alonso" AstonMartin, Finished 11),
    (Driver "Hamilton" Mercedes, DNF),
    (Driver "Stroll" AstonMartin, DSQ)
    ]

points :: Result -> Int
points (Finished n)
    | n >=1 && n <= 10 = [25, 18, 15, 12, 10, 8, 6, 4, 2, 1] !! (n - 1)
points _ = 0

getDriverName :: Driver -> String
getDriverName (Driver str team) = str

getDriverTeam :: Driver -> String
getDriverTeam (Driver str team) = show team

racePoints :: [(Driver, Result)] -> [(String, Int)]
racePoints list = map (\x -> ((getDriverName (fst x)), points (snd x))) list

teamPoints :: Team -> [(Driver, Result)] -> Int
teamPoints team list = sum $ map (\x -> if (getDriverTeam (fst x) == show team ) then (points (snd x)) else 0) list

allTeams :: [Team]
allTeams = [minBound .. maxBound]

comp :: (Team, Int) -> (Team, Int) -> (Team, Int)
comp t1@(_, x) t2@(_,y) = if x >= y then t1 else t2

mySort :: [(Team, Int)] -> [(Team, Int)]
mySort []   = []
mySort list = let raceMax = foldr1 comp list
              in raceMax : mySort (delete raceMax list)

constructorStandings :: [(Driver, Result)] -> [(Team, Int)]
constructorStandings race = mySort(map (\x -> (x,(teamPoints x race))) allTeams)

class Describable a where
    describe :: a -> String
    describeShort :: a -> String
    describeShort x = map toUpper (take 3 (describe x))

--Team - името на отбора (describe McLaren == "McLaren"); съкращението е по подразбиране
instance Describable Team where
    describe :: Team -> String
    describe team = show team

instance Describable Result where
    describe :: Result -> String
    describe (Finished n) = "P" ++ (show n)
    describe DNF        = "did not finish"
    describe DSQ        = "Disqualified"
    describeShort :: Result -> String
    describeShort (Finished n) = "P" ++ show n
    describeShort DNF          = "DNF"
    describeShort DSQ          = "DSQ"

instance Describable Driver where
    describe :: Driver -> String
    describe dr = getDriverName dr ++ " (" ++ getDriverTeam dr ++ ")"

instance (Describable a, Describable b) => Describable (a,b) where
     describe :: (Describable a, Describable b) => (a,b) -> String
     describe (a,b) = describe a ++ ": " ++ describe b
     describeShort :: (Describable a, Describable b) => (a,b) -> String
     describeShort (a,b) = describeShort a ++ " " ++ describeShort b

instance Describable a => Describable [a] where
    describe []     = ""
    describe [x]    = describe x
    describe (x:xs) = describe x ++ ", " ++ describe xs

    describeShort []     = ""
    describeShort [x]    = describeShort x
    describeShort (x:xs) = describeShort x ++ " " ++ describeShort xs

data Player = A | B
    deriving (Show, Eq)

data Point = Love | Fifteen | Thirty | Forty
    deriving (Show, Eq, Ord, Enum)

data Game = Points Point Point | Deuce | Advantage Player | Won Player
    deriving (Show, Eq)


score :: Player -> Game -> Game
score _ t@(Won _)             = t
score pl (Advantage p)
    | pl == p                 = Won pl
    | otherwise               = Deuce
score pl Deuce                = Advantage pl
score A (Points Thirty Forty) = Deuce
score B (Points Forty Thirty) = Deuce
score A (Points Forty _)      = Won A
score B (Points _ Forty)      = Won B
score A (Points p1 p2)        = Points (succ p1) p2
score B (Points p1 p2)        = Points p1 (succ p2)

playGame :: [Player] -> Game
playGame = foldl (flip score) (Points Love Love)

data Expense = Rent Double | Food String Double | Party String Double | Books Double | Transport Double
    deriving (Show, Eq)

month :: [Expense]
month = [
    Rent 250,
    Food "Кауфланд" 80,
    Food "Дюнер" 12.5,
    Party "Plaza" 60,
    Books 45,
    Transport 30,
    Food "Билла" 55,
    Party "Биад" 35,
    Party "Рожден ден на Пешо" 50,
    Food "Пица" 20
    ]

amount :: Expense -> Double
amount (Rent am)      = am
amount (Food _ am)    = am
amount (Party _ am)   = am
amount (Books am)     = am
amount (Transport am) = am

total :: [Expense] -> Double
total exp = foldr ((+) . amount) 0 exp 

isFun :: Expense -> Bool
isFun (Party _ _) = True
isFun _ = False

funRatio :: [Expense] -> Double
funRatio list = if(null funList) then 0 else roundTwoDig( (total funList) / (total list))
    where 
    funList = filter isFun list

canSurvive :: Double -> [Expense] -> Bool
canSurvive buget expList = if buget >= total expList then True else False

checkForAParty :: [Expense] -> Bool
checkForAParty exp = if null(filter isFun exp) then False else True

cutParties :: Double -> [Expense] -> [Expense]
cutParties budget expenses
    | canSurvive budget expenses || null parties = expenses
    | otherwise = cutParties budget (delete maxParty expenses)
  where
    parties  = filter isFun expenses
    maxParty = foldr1 (\p1 p2 -> if amount p1 >= amount p2 then p1 else p2) parties





data Expr = Num Double | Var String | Add Expr Expr | Mul Expr Expr | Neg Expr
    deriving (Eq)

getNum ::Maybe Double -> Double
getNum Nothing = error "Var not found"
getNum (Just x) = x

eval :: [(String, Double)] -> Expr -> Double
eval _ (Num x)         = x
eval table (Neg x)     = -(eval table x) 
eval table (Var str)   = getNum (lookup str table)
eval table (Add e1 e2) = eval table e1 + eval table e2
eval table (Mul e1 e2) = eval table e1 * eval table e2

--data Expr = Num Double | Var String | Add Expr Expr | Mul Expr Expr | Neg Expr
instance Show Expr where
    show (Num x)     = show x
    show (Var str)   = str
    show (Add e1 e2) =  show e1 ++ " + " ++ show e2 
    show (Mul e1 e2) = showFactor e1 ++ " * " ++ showFactor e2
      where
        showFactor e@(Add _ _) = "(" ++ show e ++ ")"
        showFactor e           = show e
    show (Neg e)     = case e of
        Add _ _ -> "-(" ++ show e ++ ")"
        Neg _   -> "-(" ++ show e ++ ")"
        _       -> "-" ++ show e
    
--simplify :: Expr -> Expr - опростява израза, като прилага рекурсивно (отдолу нагоре)
-- правилата e + 0 = e, 0 + e = e, e * 1 = e, 1 * e = e, e * 0 = 0, 0 * e = 0, -(-e) = e
-- и пресмята операциите върху константи (Add (Num a) (Num b) става Num (a + b), 
--аналогично за Mul и Neg)
--data Expr = Num Double | Var String | Add Expr Expr | Mul Expr Expr | Neg Expr

simplify :: Expr -> Expr
simplify expr = case expr of
    Add e1 e2 -> step (Add (simplify e1) (simplify e2))
    Mul e1 e2 -> step (Mul (simplify e1) (simplify e2))
    Neg e     -> step (Neg (simplify e))
    e         -> e
  where
    step (Add (Num a) (Num b)) = Num (a + b)
    step (Add (Num 0) e)       = e
    step (Add e (Num 0))       = e
    step (Mul (Num a) (Num b)) = Num (a * b)
    step (Mul (Num 0) _)       = Num 0
    step (Mul _ (Num 0))       = Num 0
    step (Mul (Num 1) e)       = e
    step (Mul e (Num 1))       = e
    step (Neg (Num a))         = Num (-a)
    step (Neg (Neg e))         = e
    step e                     = e

derivative :: String -> Expr -> Expr
derivative var expr = simplify (deriv expr)
  where
    deriv (Num _)     = Num 0
    deriv (Var name)
        | name == var = Num 1
        | otherwise   = Num 0
    deriv (Neg e)     = Neg (deriv e)
    deriv (Add e1 e2) = Add (deriv e1) (deriv e2)
    deriv (Mul e1 e2) = Add (Mul (deriv e1) e2) (Mul e1 (deriv e2))