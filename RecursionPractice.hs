subList :: Eq a => [a] -> [a] -> Bool
subList lstA lstB = 
        if length lstA <= length lstB
        then aux lstA lstB
        else aux lstB lstA
    where aux :: Eq a => [a] -> [a] -> Bool
          aux [] lstB = True
          aux (x:xs) lstB = 
            if x `elem` lstB 
            then aux xs lstB
            else False


sorted :: Ord a => [a] -> Bool
sorted [] = True
sorted [x] = True
sorted (x:y:xs) = 
    if (x<=y)
    then sorted (y:xs)
    else False

dropEveryNth :: Int -> [a] -> [a] 
dropEveryNth n lst = aux n lst 1
    where aux :: Int -> [a] -> Int -> [a]
          aux drop [] num = []
          aux drop (x:xs) num = 
            if num `mod` drop == 0
            then aux drop xs (num+1)
            else (x:(aux drop xs (num+1)))

crossProduct :: [a] -> [b] -> [(a,b)]
crossProduct [] lstB = []
crossProduct (x:xs) lstB = aux x lstB ++ crossProduct xs lstB
    where aux :: a -> [b] -> [(a,b)]
          aux a [] = []
          aux a (x:xs) = (a,x):(aux a xs)

