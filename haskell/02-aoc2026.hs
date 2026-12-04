import Data.Char (isSpace)
import Data.List (dropWhileEnd, sortBy)

main :: IO ()
main = do
    route <- readFile "02-aoc2026.txt"
    let route' = trim route
    putStrLn $ show $ travel road route'
    let route'' = sort' route'
    putStrLn $ show $ travel road route''


travel :: String -> String -> Int
travel _ [] = 0
travel road_ (dst:path) = length traversed + travel ahead path
    where (traversed, ahead) = visit road_ dst


visit :: String -> Char -> (String, String)
visit road dst = span' (/= dst) road


road :: String
road = drop 1 $ cycle "roygbv"


sort' = sortBy f
    where
        f 'r' _ = LT
        f _ 'r' = GT
        f 'v' _ = LT
        f _ 'v' = GT
        f 'b' _ = LT
        f _ 'b' = GT
        f 'g' _ = LT
        f _ 'g' = GT
        f 'y' _ = LT
        f _ 'y' = GT
        f 'o' _ = LT
        f _ 'o' = GT
        f _ _ = GT


-- Custom span that _also_ takes (left-delivers) the first character for which
-- the predicate is false.
span' :: (Char -> Bool) -> String -> (String, String)
span' _ [] = ("", "")
span' take (a:as) | take a = let (taken, left) = span' take as in (a:taken, left)
                  | otherwise = ([a], as)


trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace
