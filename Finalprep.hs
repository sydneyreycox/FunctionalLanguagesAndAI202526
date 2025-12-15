getPassword :: IO (Maybe String) 
getPassword = do
    putStrLn "Enter password:"
    password <- getLine
    putStrLn "Verify password:"
    secondpassword <- getLine
    if password == secondpassword
    then return (Just password)
    else return Nothing

quadruple :: (Maybe a) -> (Maybe b) -> (Maybe c) -> (Maybe d) -> Maybe (a,b,c,d)
quadruple a b c d = do
    a2 <- a
    b2 <- b
    c2 <- c
    d2 <- d
    return (a2,b2,c2,d2)

myPartition :: Ord a => (a -> Bool) -> [a] -> ([a], [a])
myPartition part [] = ([],[])
myPartition part (x:xs) = 
    let (yes,no) = myPartition part xs in
        if part x
        then ((x:yes),no)
        else (yes,(x:no))

isDigit :: Char -> Bool
isDigit ch = ch `elem` "0123456789"

class Algebraic a where
    identity :: a
    operation :: a -> a -> a

instance Algebraic String where
    identity = ""
    operation = (++)

newtype Add = Add Int deriving (Eq, Show) 
newtype Mult = Mult Int deriving (Eq, Show)

instance Algebraic Add where
    identity = Add 0
    operation (Add a) (Add b) = Add (a+b)

instance Algebraic Mult where
    identity = Mult 1
    operation (Mult a) (Mult b) = Mult (a*b)




hasZero :: (Eq a, Algebraic a) => [a] -> Bool
hasZero lst = aux lst lst  
    where 
        aux [] domain = False
        aux (x:xs) domain = if isZero x domain then True else aux xs domain
        isZero :: (Eq a, Algebraic a) => a -> [a] -> Bool
        isZero value [] = True
        isZero value domain@(x:xs) = if (value `operation` x )== value then isZero value xs else False

hasIdentity :: (Eq a, Algebraic a) => [a] -> Bool
hasIdentity [] = False
hasIdentity (x:xs) = if x == identity then True else hasIdentity xs