import Control.Monad.RWS (MonadState(put))
import System.Posix.Internals (lstat)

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

negyzetgyokN n = [ sqrt i | i <- [0..n] ]

negyzetgyokN2 n = [i ^ i |i <- [0..n]]

kobN n = [i ^ 3 | i <- [0..n]]


negyzetN x = [k | k <- [1..x], k * k == x] /= []


nemNegyzet n = take n [x | x <- [1..], null ([k | k <- [1..x], k * k == x])]

xHatvany x n = [x ^ i | i <- [0..n]]

osztokN n = [d | d <- [1..n], n `mod` d == 0, d `mod` 2 == 0]

osztokN2 n = [i | i <- [2,4..n], n `mod` i == 0]

primszamN n = n > 1 && [i | i <- [2..n-1], n `mod` i == 0] == []


primszamokN :: Integral a => a -> [a]
primszamokN n = [p | p <- [2..n], primszamN p]

osszetettN n = [ i|i <- [2..n], not (primszamN i) ]

paratlanOsszetettN n = [i | i <- [0..n], not (primszamN i), odd i]


pitagorasz n = [(a,b,c) | a <- [1..n], b <- [a..n], c <- [b..n], a^2 + b^2 == c^2]

betuszam = zip [ 'a'..'z'] [1..26]

szamok1 = zip [0..5] [ 5,4..0]

szamok2 n= [(i,n-i) | i <- [0..n]]

tfLs n = take n ls
  where
    ls = [True, False] ++ ls

main :: IO ()
main = do
  putStrLn "X hatvany n: "
  print (xHatvany 2 5)
  putStrLn "Paros osztok 48: "
  print (osztokN 48)
  putStrLn ("n ig a paratlan osszetett szamok: ")
  print (paratlanOsszetettN 100)
  putStrLn ("az n nel kisebb Pitagoraszi hármasok: " ++ show (pitagorasz 100))
  putStrLn ("a betuszam: " ++ show betuszam)
  putStrLn ("szamok1: " ++ show szamok1)