import Data.List (sortBy)
import Debug.Trace

main :: IO ()
main = do
  example <- (readFile "2/example.txt" >>= (\input -> return (filter (/= '\n') input)))
  example2 <- (readFile "2/example2.txt" >>= (\input -> return (filter (/= '\n') input)))
  actual <- (readFile "2/actual.txt" >>= (\input -> return (filter (/= '\n') input)))
  _ <- putStrLn ("Example: " ++ (solve example))
  _ <- putStrLn ("Actual: " ++ (solve actual))
  _ <- putStrLn ("Example P2: " ++ (solve (sortBy (\x y -> compare (charOrder y) (charOrder x)) example2)))
  _ <- putStrLn ("Actual P2: " ++ (solve (sortBy (\x y -> compare (charOrder y) (charOrder x)) actual)))
  return ()

solve :: String -> String
solve input =
  let foldFunc =
        ( \destination (world, totalDistance) ->
            let (world', distance) = travelTo destination world
             in (world', totalDistance + distance)
        )
      initialState = (waypoints, 0)
      (_, result) = foldr foldFunc initialState (reverse input)
   in show result

travelTo :: Char -> [Char] -> ([Char], Int)
travelTo destination (current : world')
  | current == destination = (('x' : world'), 0)
  -- \^ replace current with x to make sure we always search for the next occurance
  | current /= destination =
      let (world'', distance) = travelTo destination world'
       in (world'', distance + 1)

waypoints :: [Char]
waypoints =
  let infinite = cycle ['r', 'o', 'y', 'g', 'b', 'v']
   in ('x' : drop 1 infinite)
-- ^ replace first with an x to make sure we never start with a destination 0

-- | assuming we start at a red, this will map the chars to their values
charOrder :: Char -> Int
charOrder 'r' = 5
charOrder 'v' = 4
charOrder 'b' = 3
charOrder 'g' = 2
charOrder 'y' = 1
charOrder 'o' = 0
