import Data.List (group, sort, sortBy)

main :: IO ()
main = do
  exampleInput <- readFile "1/example.txt"
  actualInput <- readFile "1/actual.txt"
  _ <- putStrLn $ "Actual: " ++ (solve actualInput)
  _ <- putStrLn $ "Example: " ++ (solve exampleInput)
  _ <- putStrLn $ "Actual2: " ++ (solveP2 actualInput)
  _ <- putStrLn $ "Example2: " ++ (solveP2 exampleInput)
  return ()

solveP2 :: String -> String
solveP2 input =
  let (x1, x2, x3) = worstThree (lines input)
      x1Int = read x1 :: Integer
      x2Int = read x2 :: Integer
      x3Int = read x3 :: Integer
   in show (x1Int * x2Int * x3Int)

solve :: String -> String
solve input =
  let (x1, x2, x3) = topThree (lines input)
      x1Int = read x1 :: Integer
      x2Int = read x2 :: Integer
      x3Int = read x3 :: Integer
   in show (x1Int * x2Int * x3Int)

topThree :: (Ord a) => [a] -> (a, a, a)
topThree xs =
  let mostCommon = sortBy (\x1 x2 -> compare (length x2) (length x1)) (group (sort xs))
   in case mostCommon of
        (x1 : _) : (x2 : _) : (x3 : _) : _ -> (x1, x2, x3)

worstThree :: (Ord a) => [a] -> (a, a, a)
worstThree xs =
  let mostCommon = sortBy (\x1 x2 -> compare (length x1) (length x2)) (group (sort xs))
   in case mostCommon of
        (x1 : _) : (x2 : _) : (x3 : _) : _ -> (x1, x2, x3)
