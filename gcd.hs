
gcd' 0 b = b
gcd' a 0 = a
gcd' a b 
	| a > b = gcd' b $ a `mod` b
	| otherwise = gcd' a $  b `mod` a


gcdExtended :: Int -> Int -> (Int, Int)
gcdExtended a b = let
