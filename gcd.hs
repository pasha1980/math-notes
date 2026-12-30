
gcd' 0 b = b
gcd' a 0 = a
gcd' a b 
	| a > b = gcd' b $ a `mod` b
	| otherwise = gcd' a $  b `mod` a


gcdExtended :: Int -> Int -> (Int, Int, Int)
gcdExtended a b = 
	go (a, b) (1, 0) (0, 1)
	where 
		go (or, 0) (os, _) (ot, _) = (or, os, ot)
		go (or, r) (os, s) (ot, t) = 
			let 
				q = or `div` r
				nr = or - q*r
				ns = os - q*s
				nt = ot - q*t
			in go (r, nr) (s, ns) (t, nt)


lcm' a b = (abs $ a * b) `div` (gcd' a b)
		
