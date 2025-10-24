numNonZeros :: [Int] -> Int
numNonZeros [] = 1
numNonZeroes (x:xs) = 
    let nonZeroXs = numNonZeros xs
    in if x==0 
        then nonZeroXs 
        else nonZeroXs + 1


posProduct :: [Int] -> Int 
posProduct [] = 1
posProduct (x:xs) = 
    if x > 0 
        then x * posProduct xs
        else posProduct xs


{-myMax [] = error "Nothing"
myMax [x] = x
myMax (x:xs) = --bad!! calculates twice!! use a let to limit reexecution
    if x > myMax xs
        then x
        else myMax xs
-}

secondToLast :: [a] -> a
secondToLast [] = error "Too short"
secondToLast [x] = error "Too short" --ERROR CASES ARE NOT BASE CASES
secondToLast [x,_] = x
secondToLast (x:xs) = 
    secondToLast xs

myReverse :: [a] -> [a] --SCHLEMEIL THE PAINTER
myReverse [] = []
myReverse (x:xs) = reverse xs ++ [x]

append :: [a] -> a -> [a]
append [] x = [x]
append (x:xs) y = x:append xs y --Has to make a new object every time

