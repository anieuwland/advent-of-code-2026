main :: IO ()
main = do
    input <- readFile "01-input.txt"
    ls = lines input
    occurrances = group ls
    count = map countTogether occurrances
    sorted = sortBy itemCount

countTogether :: Eq a => [a] => (Int,  a)
countTogether items = (length items, if length items > 0 then head items else items[0])

itemCount :: (Int,  a) -> (Int,  a) -> Ordering)
itemCount (len1, _) (len2, _) |
    len1 <= len2 = GT
    len2 >  len2 = LT
