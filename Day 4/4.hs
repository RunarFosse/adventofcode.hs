-- 1

matches :: String -> String -> Bool
matches pattern barcode = all (\(p, b) -> b == p || p == '?' || b == '?') $ zip pattern barcode

canPrint :: String -> String -> Bool
canPrint _ "" = True
canPrint pattern barcode = matches pattern prefix && canPrint newPattern suffix
                        where (prefix, suffix) = (take (length pattern) barcode, drop (length pattern) barcode)
                              newPattern = map (\(p, b) -> if b == '?' then p else b) $ zip pattern prefix

computeInstructions :: String -> Int
computeInstructions barcode = head [instructions | instructions <- [1..length barcode], canPrint (replicate instructions '?') barcode]

-- 2

main :: IO ()
main = do
        barcodes <- lines <$> readFile "Day 4/4.txt"
        let instructions = (sum . map computeInstructions) barcodes
            instructionsLong = computeInstructions (concat barcodes)
        putStrLn $ show instructions
        putStrLn $ show instructionsLong
        