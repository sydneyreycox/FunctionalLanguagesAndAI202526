pythag :: [(Integer, Integer, Integer)]
pythag = [(a,b,c)|a<-[1..100],b<-[1..100],c<-[1..100],a^2+b^2==c^2,a<=b]

divisors :: Integer -> [Integer]
divisors x = [mult | mult <- [2..(x`div`2)],x `mod` mult == 0]

isPerfect :: Integer -> Bool
isPerfect x = sum (divisors x) + 1 == x

isPrime :: Integer -> Bool
isPrime x = null (divisors x)

perfects, primes :: [Integer]
perfects = [x | x <- [1..], isPerfect x]
primes = [x | x <- [1..], isPrime x]


flatten :: [[a]] -> [a]
flatten inp = [x|xs<-inp,x<-xs]