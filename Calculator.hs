module Calculator where 

import Text.Read (readMaybe)
--import Ghool

data Token = NumTok Double | OpTok Operator deriving (Show, Eq)
data Operator = Mult | Div | Minus | Plus deriving (Show, Eq)
data Exp = OpExp Operator Exp Exp | NumExp Double deriving (Show,Eq)

{-instance Ghool Operator where
    spook Mult = True
    spook Plus = True
    spook Minus = False
    spook Div = False
    troo = Plus
    foolse = Minus

instance Ghool Double where
    spook x = (snd $ properFraction x) == 0
    troo = 0
    foolse = 0.5

instance Ghool Token where
    spook (NumTok x) = spook x
    spook (OpTok op) = spook op
    troo = (NumTok 0)
    foolse = (OpTok Minus)

instance Ghool 
-}
lexer :: String -> [Token]
lexer str = map lexWord $ words str 

lexWord :: String -> Token
lexWord str = case str of --woaw so much soul
    "+" -> OpTok Plus
    "-" -> OpTok Minus
    "*" -> OpTok Mult
    "/" -> OpTok Div
    x -> case (readMaybe x :: Maybe Double) of
            Just a -> NumTok a
            Nothing -> error $ (show x) ++ " is not a valid Token" 


inputOne, inputTwo, inputThree :: String
inputOne   = "+ 7 * 3 2"
inputTwo   = "- + 79 4 * 8 2"
inputThree = "* + 3 - 79 8 2"

tokensOne, tokensTwo, tokensThree :: [Token]
tokensOne = [OpTok Plus,NumTok 7.0,OpTok Mult,NumTok 3.0,NumTok 2.0]
tokensTwo = [OpTok Minus,OpTok Plus,NumTok 79.0,NumTok 4.0,OpTok Mult,NumTok 8.0,NumTok 2.0]
tokensThree = [OpTok Mult,OpTok Plus,NumTok 3.0,OpTok Minus,NumTok 79.0,NumTok 8.0,NumTok 2.0]

exprOne, exprTwo, exprThree :: Exp
exprZero = NumExp 10
exprOne = OpExp Plus (NumExp 7) (OpExp Mult (NumExp 3) (NumExp 4))
exprTwo = OpExp Minus exprTwoA exprTwoB
exprTwoA = (OpExp Plus (NumExp 79.0) (NumExp 4.0))
exprTwoB = (OpExp Mult (NumExp 8.0) (NumExp 2.0))
exprThree = OpExp Mult (OpExp Plus (NumExp 3.0)
                                   (OpExp Minus (NumExp 79.0) 
                                                (NumExp 8.0)))
                       (NumExp 2.0) 

parser :: [Token] -> Exp
parser [] = error "Invalid Token List"
parser lst = 
    let (output, remainder) = aux lst in 
        if null remainder 
        then output 
        else error "Invalid Token List"
    where aux ((NumTok n):xs) = ((NumExp n), xs)
          aux ((OpTok op):xs) = ((OpExp op tempExp1 tempExp2),toks2)
            where (tempExp1,toks1) = aux xs
                  (tempExp2,toks2) = aux toks1


eval :: Exp -> Double
eval (NumExp d) = d
eval (OpExp Plus e1 e2) = (eval e1) + (eval e2)
eval (OpExp Minus e1 e2) = (eval e1) - (eval e2)
eval (OpExp Mult e1 e2) = (eval e1) * (eval e2)
eval (OpExp Div e1 e2) = (eval e1) / (eval e2)