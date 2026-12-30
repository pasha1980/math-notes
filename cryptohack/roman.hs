import Data.Char (chr, isAsciiLower, isAsciiUpper, ord)

main :: IO ()
main = do
	input <- getContents
	mapM_ putStrLn $ allSolutions input

allSolutions :: String -> [String]
allSolutions input = map (\x -> map (shiftChar x) input) [1..32]

shiftChar :: Int -> Char -> Char
shiftChar n c
  	| isAsciiLower c = chr ((ord c - ord 'a' + n) `mod` 26 + ord 'a')
	| isAsciiUpper c = chr ((ord c - ord 'A' + n) `mod` 26 + ord 'A')
  	| otherwise      = c
