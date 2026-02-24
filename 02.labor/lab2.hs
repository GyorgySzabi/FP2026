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

main :: IO ()
main = do
    let fel1 = szjSzorzat 1234
    print fel1