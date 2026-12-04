import Control.Monad (guard)
import Data.List ((!?))
import Data.Maybe

-- We will be searching for squares
-- #.#.#
-- .....
-- ..#..
-- .....
-- #...#
-- Here there is a single square
-- we will search the 2d map row by row and we will search through each row column by column.
-- Whenever we find a #, we will look for another one in the same row, if we find one, we will make sure a # exists in same column + distance rows, we will also make sure another # exists at column + distance, row + distance
-- If we find a square, we will store the coordinates of all corners, otherwise we will continue

-- Enumerate rows
-- Enumerate columns
-- For each char if #, look for another # in the same row
-- If found, take the distance and ensure other #s exist
-- If yes, pure all four corners

main :: IO ()
main = do
  example <- readFile "3/example.txt"
  actual <- readFile "3/actual.txt"
  _ <- putStrLn (solve example)
  _ <- putStrLn (solve actual)
  _ <- putStrLn ("Part 2 example: " ++ (solve2 example))
  _ <- putStrLn ("Part 2 actual: " ++ (solve2 actual))
  pure ()

solve :: String -> String
solve input = show $ length (searchSquares (lines input))

data Coordinate = Coordinate {x, y :: Int}

type Row = [Char]

type World = [Row]

type Square = (Coordinate, Coordinate, Coordinate, Coordinate)

searchSquares :: World -> [Square]
searchSquares world = do
  (rowY, row) <- zip [0 ..] world
  (topLeftX, '#') <- zip [0 ..] row
  let topLeft = Coordinate {x = topLeftX, y = rowY}
  squaresWithTopLeft world topLeft

squaresWithTopLeft :: World -> Coordinate -> [Square]
squaresWithTopLeft world topLeftCoordinate = do
  (topRightCornerX, '#') <- restOfTheRow
  let topRightCorner = topLeftCoordinate {x = topRightCornerX}
  maybeToList (lookUpSquareAtTopLeftTopRight world topLeftCoordinate topRightCorner)
  where
    row = rowAt world topLeftCoordinate
    restOfTheRow = zip [x topLeftCoordinate + 1 ..] (drop (x topLeftCoordinate + 1) row)

lookUpSquareAtTopLeftTopRight :: World -> Coordinate -> Coordinate -> Maybe Square
lookUpSquareAtTopLeftTopRight world topLeft topRight
  | tileAt world bottomLeft == Just '#',
    tileAt world bottomRight == Just '#' =
      Just (topLeft, topRight, bottomLeft, bottomRight)
  | otherwise = Nothing
  where
    distance = x topRight - x topLeft
    bottomLeft = topLeft {y = y topLeft + distance}
    bottomRight = topRight {y = y topRight + distance}

rowAt :: World -> Coordinate -> Row
rowAt world coordinate = world !! y coordinate

tileAt :: World -> Coordinate -> Maybe Char
tileAt world coordinate = do
  row <- world !? y coordinate
  row !? x coordinate

-- For part 2, we will be enumerating all the corners again.
-- But this time, the distance won't be scalar, it will be a vec value
-- Plan is, find a corner, then get all the corners that come after it in the x axis
-- Once we get all these, get the distance vector
-- Then apply the distance vector to both corners and see if it's a square, if it is, we're good to go
-- Once we get the distance vec of b - a (vec going from top left to top right)
-- We will apply that to top left by first swapping the components
-- then again swap the components and apply it to the top right corner
-- .#...
-- ...#.
-- #....
-- ..#..
-- -----
-- ...#.
-- .#...
-- ....#
-- ..#..

solve2 :: String -> String
solve2 input = show (length (searchSquares2 (lines input)))

searchSquares2 :: World -> [Square]
searchSquares2 world = do
  (rowY, row) <- zip [0 ..] world
  (tileX, '#') <- zip [0 ..] row
  squaresWithTopLeft2 world Coordinate {x = tileX, y = rowY}

squaresWithTopLeft2 :: World -> Coordinate -> [Square]
squaresWithTopLeft2 world topLeft = do
  topRight <- cornersAtRight
  maybeToList (lookUpSquareAtTopLeftTopRight2 world topLeft topRight)
  where
    cornersAtRight = cornersAtRightOf world topLeft

lookUpSquareAtTopLeftTopRight2 :: World -> Coordinate -> Coordinate -> Maybe Square
lookUpSquareAtTopLeftTopRight2 world topLeft topRight = do
  guard (deltaY >= 0)
  '#' <- tileAt world bottomLeftCoordinate
  '#' <- tileAt world bottomRightCoordinate
  pure (topLeft, topRight, bottomLeftCoordinate, bottomRightCoordinate)
  where
    deltaX = x topRight - x topLeft
    deltaY = y topRight - y topLeft
    plusX = -deltaY
    plusY = deltaX
    bottomLeftCoordinate = Coordinate {x = plusX + x topLeft, y = plusY + y topLeft}
    bottomRightCoordinate = Coordinate {x = plusX + x topRight, y = plusY + y topRight}

cornersAtRightOf :: World -> Coordinate -> [Coordinate]
cornersAtRightOf world at =
  [ Coordinate {x = tileX, y = rowY}
  | (rowY, row) <- zip [0 ..] world,
    (tileX, '#') <- zip [0 ..] row,
    tileX > x at
  ]
