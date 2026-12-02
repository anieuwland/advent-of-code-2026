import Data.Char (isSpace)
import Data.List (dropWhileEnd, span)

main :: IO ()
main = do
    route <- readFile "02-aoc2026.txt"
    let route' = trim route
    putStrLn $ show $ travel road route'


travel :: String -> String -> Int
travel _ [] = 0
travel road_ (dst:path) = length traversed + travel ahead path
    where (traversed, ahead) = visit road_ dst


visit :: String -> Char -> (String, String)
visit road dst =
    case span (/= dst) road of
        (before, matched:after) -> (before ++ [matched], after)
        (before, [])            -> (before, [])


road :: String
road = drop 1 $ cycle "roygbv"


trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace


-- route :: String
-- route = "roygbv"
-- route = "vbgyor"
-- route = "vvvvvv"
