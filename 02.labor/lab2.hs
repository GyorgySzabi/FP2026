import Distribution.Simple.Utils (xargs)

szjSzorzat 0 = 1
szjSzorzat x
    | x < 0    = error "Negativ szam nem lehet"
    | otherwise = mod x 10 * szjSzorzat (div x 10)

szjSzorzat2 x
    | x < 0     = error "Negativ szam nem lehet"
    | x == 0    = 1
    | otherwise = mod x 10 * szjSzorzat (div x 10)

szjSzam 0 = 0
szjSzam x = 1 + szjSzam (div x 10)

szjSzam2 x
    | x < 0     = error "Negativ szam nem lehet"
    | x == 0    = 0
    | otherwise = 1 + szjSzam (div x 10)


szjOsszeg n
    | n < 0 = szjOsszeg (abs n)
    | div n 10 == 0 = mod n 10
    | otherwise = mod n 10 + szjOsszeg (div n 10)


szjSzam3 n 
    | n <0 = szjSzam (abs n)
    | div n 10 == 0 = 1
    | otherwise = 1 + szjSzam (div n 10)


szamOsszeg :: Int -> Int -> Int
szamOsszeg n szj
 | szj > 10  = error " nem szamjegy "
 | div n 10 == 0 = if mod n 10 == szj then szj else 0
 | otherwise = if mod n 10 == szj
               then szj + szamOsszeg (div n 10) szj
               else szamOsszeg (div n 10) szj


parosSzj :: Int -> Int
parosSzj n
    | n < 0 = parosSzj (abs n)
    | n < 10 = if even n then 1 else 0
    | otherwise = if even (mod n 10)
                  then 1 + parosSzj (div n 10)
                  else parosSzj (div n 10)

lgSzj n lg
    | n < 0 = lgSzj (abs n) lg 
    | n < 10 = if mod n 10 == lg then 1 else 0
    |otherwise = if mod n 10 == lg
                  then 1 + lgSzj (div n 10) lg
                  else lgSzj (div n 10) lg

bSzamSzj n b d 
    | n < 0 = error "neg szam"
    | n < b = if mod n b == d then 1 else 0
    | otherwise = if mod n b == d then 1 + bSzamSzj (div n b) b d
                  else bSzamSzj (div n b) b d

fibo n 
    | n < 0 = error "neg szam"
    | n == 0 = 0
    | n == 1 = 1
    | otherwise = fibo (n - 1) + fibo (n - 2)

fiboSg a b res n 
    | n == 0 = res
    | otherwise = fiboSg b (a + b) (res + b) (n - 1)

fiboSzamok n = map (fiboSg 0 1 0) [0..n]

fiboN2 n = fiboSzamok n !! n

ls2 = [(1234, 1), (5678, 2), (9012, 3)]
szamOsszegLs = map (uncurry szamOsszeg) ls2


 
main :: IO ()
main = do
    let fel1 = szjSzorzat 1234
    print fel1