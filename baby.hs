squareMe x = x*x
squareUs x y = x*x+y*y
doubleLess100 x = if x > 100
    then x
    else x*2
middle x y z =
    -- Write your code here
    if x == minimum [x,y,z]
        then min y z
    else if y == minimum [x,y,z]
        then min x z
    else min x y
hasPunctuation word =
    not (null word) && ((last word == '.') || (last word == '!') || (last word == '?'))


