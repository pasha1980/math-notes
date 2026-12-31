import Data.Char (chr, ord)
import Data.Maybe (catMaybes)
import Data.Bits (testBit)
import Numeric (showHex)

-- very unsafe, I know
fromHexString :: String -> [Int]
fromHexString (a:b:tail) =
	(read ['0','x',a,b]) : fromHexString tail
fromHexString [] = []

hexToBase64 :: String -> String
hexToBase64 input = 
	let
		hexList = fromHexString input
		bits = concat $ map (toBits 8) hexList
	in encode bits
	where 
		encode [] = []
		encode bits = (base64Chr $ bitsToInt $ take 6 bits) : (encode $ drop 6 bits)

fromBase64String :: String -> String
fromBase64String input = 
	let 
		cleared = catMaybes $ map base64Clear input
		indexes = map base64Ord cleared
		bits = concat $ map toBits6 indexes
	in decode bits
	where 	
		decode [] = []
		decode bits = 
			(chr $ bitsToInt $ take 8 bits) : (decode $ drop 8 bits)


base64Clear :: Char -> Maybe Char
base64Clear '=' = Nothing
base64Clear '-' = Just '+'
base64Clear '_' = Just '/'
base64Clear char = Just char

base64Ord :: Char -> Int
base64Ord char
	| char >= 'A' && char <= 'Z' = ord char - ord 'A'
	| char >= 'a' && char <= 'z' = ord char - ord 'a' + 26
	| char >= '0' && char <= '9' = ord char - ord '0' + 52
	| char == '+' = 62
	| char == '/' = 63

base64Chr :: Int -> Char
base64Chr int
	| int >= 0 && int <= 25 = chr ((ord 'A') + int)
	| int >= 26 && int <= 51 = chr ((ord 'a') + int - 26)
	| int >= 52 && int <= 61 = chr ((ord '0') + int - 52)
	| int == 62 = '+'
	| int == 63 = '/'

bitsToInt :: [Int] -> Int
bitsToInt = foldl' (\acc b -> acc * 2 + b) 0

toBits :: Int -> Int -> [Int]
toBits w x = [if testBit x i then 1 else 0 | i <- [w - 1, w - 2 .. 0]]

toBits6 :: Int -> [Int]
toBits6 = toBits 6


stringToInteger :: String -> Int
stringToInteger input = 
	read ("0x" ++ (concat $ map (\x -> showHex (ord x) "") input))


integerToString :: Int -> String
integerToString input = 
	map chr $ fromHexString $ showHex input ""
