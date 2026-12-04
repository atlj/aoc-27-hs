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
-- If yes, return all four corners

main :: IO ()
main = do
  example <- readFile "3/example.txt"
  actual <- readFile "3/actual.txt"
  _ <- putStrLn (solve example)
  _ <- putStrLn (solve actual)
  return ()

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
