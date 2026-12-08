-- 1

iterateSeed :: Int -> String -> String
iterateSeed 0 seed = seed ++ iterateSeed 1 seed
iterateSeed n seed = addition ++ iterateSeed (n + 1) (seed ++ addition)
                        where addition = (reverse . take n . drop (n - 1)) seed

computePassword :: String -> Int -> Int -> String
computePassword seed start length' = (take length' . drop (start - 1) . iterateSeed 0) seed

-- 2

inferPassword :: String -> Int -> Int -> String
inferPassword _ _ 0 = ""
inferPassword seed start length' | start <= length seed = (head . drop (start - 1)) seed : inferPassword seed (start + 1) (length' - 1)
                                 | otherwise = inferPassword seed characterIndex 1 ++ inferPassword seed (start + 1) (length' - 1)
                    where index = start - length seed
                          iteration = ceiling (((sqrt . fromIntegral) (1 + 8 * index) - 1.0) / 2.0)
                          cumulativeLength = ((iteration - 1) * iteration) `div` 2
                          position = index - 1 - cumulativeLength
                          characterIndex = iteration - position + (iteration - 1)

main :: IO ()
main = do
        input <- map (last . words) <$> lines <$> readFile "Day 8/8.txt"
        let (seed, start, length) = (head input, read (input !! 1) :: Int, read (input !! 2) :: Int)
            password = computePassword seed start length
            passwordTrue = inferPassword seed (start + 100000000000000) length
        putStrLn password
        putStrLn passwordTrue
        