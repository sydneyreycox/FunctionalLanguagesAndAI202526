import Data.List --Sort function!
import Debug.Trace

noDups :: Eq a => [a] -> [a]
noDups [] = []
noDups (x:xs) = 
    if x `elem` xs
    then noDups xs
    else x:noDups xs

noDupsSorted :: Eq a => [a] -> [a]
noDupsSorted [] = [] 
noDupsSorted [x] = [x]
noDupsSorted (x:y:xs) = 
    if x == y 
    then noDupsSorted (y:xs)
    else x:noDupsSorted (y:xs)

noDupsTricky :: Ord a => [a] -> [a]
noDupsTricky xs = noDupsSorted (sort xs)

noDupsFirst :: Eq a => [a] -> [a]
noDupsFirst lst  = reverse $ aux lst []
  where aux [] acc =  acc
        aux (x:xs) acc =  
            if x `elem` acc
            then aux xs acc
            else aux xs (x:acc)

rev :: [a] -> [a]
rev lst = aux lst []
  where aux [] acc = acc
        aux (x:xs) acc =
            aux xs (x:acc)

