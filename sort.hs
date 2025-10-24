mySort :: Ord a => [a] -> [a]
mySort [] = []
mySort [x] = [x]
mySort xs = 
    let pivot = head xs
        lessers = [y | y <- tail xs, y<pivot]
        greatrs = [y | y <- tail xs, y>=pivot]
    in (mySort lessers) ++ [pivot] ++ (mySort greatrs) 

