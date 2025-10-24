evens :: [Int] -> [Int]
evens [] = []
evens (x:xs) = if x `mod` 2 == 0
                then x:evens xs 
                else evens xs 


positives :: [Int] -> [Int]
positives [] = []
positives (x:xs) = if x>0
                then x:positives xs 
                else positives xs 

alphas :: String -> String
alphas [] = []
alphas (x:xs) = if x `elem` ['A'..'Z'] || x `elem` ['a'..'z']
                then x:alphas xs 
                else alphas xs 

select :: [a] -> (a -> Bool) -> [a]
select [] func = []
select (x:xs) func = if func x
                then x:select xs func 
                else select xs func 

evensHOF :: [Int] -> [Int]
evensHOF lst = select lst isEven

isEven :: Int -> Bool
isEven num = num `mod` 2 == 0


positivesHOF :: [Int] -> [Int]
positivesHOF lst = select lst (>0)

alphasHOF :: String -> String
alphasHOF lst = select lst (`elem` (['A'..'Z']++['a'..'z']))