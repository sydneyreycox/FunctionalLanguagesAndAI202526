import Data.List

--Define myAnd :: [Bool] -> Bool to take the conjunction of a list.
myAnd :: [Bool] -> Bool 
myAnd bools = foldr (&&) True bools

--Using a fold, define positives :: [Int] -> [Int] that returns the positive elements.
positives :: [Int] -> [Int] 
--positives [] = []
--positives (x:xs) = if (x > 0) then [x] else []) ++ positives (xs)
positives xs = foldr (\val lst -> (if (val > 0) then [val] else []) ++ lst) [] xs

--Redefine zeroDetector :: [Int] -> Bool using a fold
zeroDetector :: [Int] -> Bool
zeroDetector lst = foldr (\x bool -> x == 0 || bool) False lst

--Redefine splitOnParity :: [Int] -> ([Int], [Int]) using a fold instead of filters.
splitOnParity lst = foldr (\x (a,b) -> if x `mod` 2 == 0 then (x:a,b) else (a,x:b)) ([],[]) lst

--Define sumValues :: [(a, Int)] -> Int that sums the values of an association list.
sumValues :: [(a, Int)] -> Int 
sumValues assocs = sum $ map (snd) assocs

--Define bestKey :: [(a, Int)] -> a that finds the key with the maximum value.
bestKey :: Ord a => [(a, Int)] -> a 
bestKey assocs = snd $ maximum (map (\(a,b) -> (b,a) ) assocs)

--Define a higher-order function exists :: (a -> Bool) -> [a] -> Bool that takes 
--a predicate, a list, and returns true if the predicate is true for anything in the list. 
--    Using recursion.
exists :: (a -> Bool) -> [a] -> Bool 
exists = undefined

--    (Optional) using a fold.
existsFold :: (a -> Bool) -> [a] -> Bool 
existsFold = undefined

--Rewrite zeroDetector using only exists.
zeroDetectorExists :: [Int] -> Bool
zeroDetectorExists xs = undefined

--Using exists, define isPrime :: Int -> Bool
isPrime :: Int -> Bool
isPrime n = undefined
--Hint: First define isMultiple :: Int -> Int -> Bool that takes two Ints and returns True 
--if the first can be divided by the second.

--Using a fold, define range :: [Int] -> (Int,Int) that returns the minimum and maximum elements
range :: [Int] -> (Int,Int) 
range xs = undefined