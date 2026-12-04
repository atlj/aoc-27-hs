import Debug.Trace

main :: IO ()
main = do
  example <- readFile "2/example.txt"
  actual <- readFile "2/actual.txt"
  _ <- putStrLn ("Example: " ++ (solve example))
  _ <- putStrLn ("Actual: " ++ (solve actual))
  return ()

solve :: String -> String
solve input =
  let foldFunc =
        ( \destination (world, totalDistance) ->
            let (world', distance) = travelTo destination world
             in (world', totalDistance + distance)
        )
      initialState = (waypoints, 0)
      (_, result) = foldr foldFunc initialState (reverse (filter (/= '\n') input))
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
