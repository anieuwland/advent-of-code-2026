import Data.List (groupBy, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M

main :: IO ()
main = do
    input <- readFile "01-input.txt"
    let values = map read $ lines input
    let counts = foldr tally M.empty values
    let sorted = sortBy (\(_, a) (_, b) -> compare b a) (M.toList counts)
    let top3 = take 3 sorted
    putStrLn $ show top3
    let top3 = map fst $ take 3 sorted
    let answer = foldr (*) 1 top3
    putStrLn $ show answer

tally :: Int -> Map Int Int -> Map Int Int
tally key map = M.insertWith (\old new -> old + new) key 1 map
