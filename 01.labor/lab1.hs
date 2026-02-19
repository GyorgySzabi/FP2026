
osszeg :: Int -> Int -> Int
osszeg a b = a + b

kulonbseg :: Double -> Double -> Double
kulonbseg a b = a - b

szorzat :: Int -> Int -> Int
szorzat a b = a * b


hanyados :: Double -> Double -> Double
hanyados a b = a / b

osztmar a b = mod a b

osztmar2 a b = a `mod` b

elsoF a b = (-b) / a

abszolut a
    | a < 0     = -a
    | otherwise = a

abszolut2 a = if a < 0 then -a else a

elojel n
  | n<0 = "negativ"
  | n>0 = "pozitiv"
  | otherwise = "nulla"

max a b 
    | a > b = a
    | otherwise = b