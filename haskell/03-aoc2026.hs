import Data.Array (Array, listArray, (!))

type Field = Array Int Char

main :: IO ()
main = do
    input <- readFile "03-aoc2026.txt"
    let field = toField $ lines input
    let width = round $ sqrt $ fromIntegral $ length field  -- asumes a square
    let answer = countSquares field width
    print answer


countSquares :: Field -> Int -> Int
countSquares field width = sum $ map (countSquaresAt field width) [0..length field]


countSquaresAt :: Field -> Int -> Int -> Int
countSquaresAt field width offset = length [dim | dim <- dims, check width offset dim field]
    where remainingX = width - 1 - offset `mod` width
          remainingY = width - 1 - offset `div` width
          dims = [1..(min remainingX remainingY)]


-- Check if for this configuration a square of #s can be found
check :: Int -> Int -> Int -> Field -> Bool
check width offset dim field = all (== '#') $ map (field !) [tl, tr, bl, br]
    where tl = offset
          tr = tl + dim
          bl = tl + dim * width
          br = bl + dim


toField :: [String] -> Field
toField rows = listArray (0, length field) field
    where field = concat rows


-- Run with: ghc 03-aoc2026.hs -e testSamples
testSamples :: IO ()
testSamples = do
    mapM_ testCase
        [ ("sample1", sample1)
        , ("sample2", sample2)
        , ("sample3", sample3)
        , ("sample4", sample4)
        , ("sample5", sample5)
        , ("sample6", sample6)
        , ("sample7", sample7)
        , ("sample8", sample8)
        , ("sample9", sample9)
        , ("sample10", sample10)
        ]
    putStrLn "All samples passed."
  where
    testCase (name, (input, expected)) = do
        let rows = lines input
            actual = countSquares (toField rows) (length $ head rows)
        if actual == expected
            then putStrLn $ name ++ ": passed"
            else putStrLn $
                name ++ ": expected " ++ show expected
                     ++ ", got " ++ show actual


sample1 = ("#..#\n.##.\n.##.\n#..#", 2) :: (String, Int)
sample2 = ("#...#\n.....\n..#.#\n.....\n#.#.#", 2) :: (String, Int)
sample3 = ("#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#", 2) :: (String, Int)
sample4 = ("#.###\n.##.#\n##.##\n.#.#.\n.##.#", 1) :: (String, Int)
sample5 = ("#.#.#\n.....\n#.#.#\n.....\n#.#.#", 5) :: (String, Int)
sample6 = ("#####\n#####\n#####\n#####\n#####", 30) :: (String, Int)
sample7 = ("#...#\n.....\n.....\n.....\n#...#", 1) :: (String, Int)
sample8 = ("#.###\n.##.#\n##.##\n.#.#.\n.##.#", 1) :: (String, Int)
sample9 = (".#..#\n.....\n.....\n.#..#\n.....", 1) :: (String, Int)
sample10 = (".....\n.....\n.##..\n.##..\n.....", 1) :: (String, Int)
