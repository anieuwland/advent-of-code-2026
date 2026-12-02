import Data.List (groupBy, sortBy, nub, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M

-- main :: IO ()
-- main = do
--     input <- readFile "01-input.txt"
--     let answer = (take 3 $ reverse $ nub $ sort $ map read $ lines input) :: [Int]
--     putStrLn $ show answer
--     putStrLn $ show $ product answer


main :: IO ()
main = do
    input <- readFile "01-aoc2026.txt"
    let values = map read $ lines input
    let counts = M.toList $ foldr tally M.empty values
    -- Most common 3
    putStrLn $ show $ answer most counts
    -- Least common 3
    putStrLn $ show $ answer least counts
  where most = (\(_, a) (_, b) -> compare b a)
        least = (\(_, a) (_, b) -> compare a b)


answer :: ((Int, Int) -> (Int, Int) -> Ordering) -> [(Int, Int)] -> Int
answer comparator counts = foldr (*) 1 top3
  where top3 = map fst $ take 3 $ sortBy comparator counts


tally :: Int -> Map Int Int -> Map Int Int
tally key map = M.insertWith (\old new -> old + new) key 1 map
