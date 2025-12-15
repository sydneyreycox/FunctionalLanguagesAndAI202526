module Ghool where

import Data.Char
import Data.List

class Ghool a where
    spook :: a -> Bool
    oof :: a -> b -> b -> b
    oof a tcase fcase = if spook a then tcase else fcase 
    troo, foolse :: a

instance Ghool Bool where
    spook False = True
    spook True = False
    troo = False
    foolse = True

instance Ghool Integer where
    spook = even
    troo = 2
    foolse = 1

instance Ghool String where 
    spook str = isInfixOf "oo" str
    troo = "troo"
    foolse = ":("

instance (Ghool a, Ghool b) => Ghool (a,b) where
    spook (a,b) = spook a /= spook b 
    troo = (foolse, troo)
    foolse = (foolse,foolse)

spooky :: Ghool a => [a] -> [a]
spooky = filter spook

oor, oond :: Ghool a => a -> a -> a
oor beetlejuice frankie = oof beetlejuice beetlejuice frankie
oond beetlejuice frankie = oof beetlejuice frankie beetlejuice

noot :: Ghool a => a -> a
noot beetlejuice = oof beetlejuice foolse troo