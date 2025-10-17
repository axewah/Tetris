{- |
Module : Shapes
Description : Types and functions for shapes. The list of all
tetris pieces.
Copyright : (c) TDA555/DIT441, Introduction to Functional
Programming
License : BSD
Maintainer : alexg@chalmers.se
Stability : experimental
Authors : Axel Wahlbeck, Sakshi Kashyap
Lab group : 33
-}
module Shapes where

import Data.List (transpose)
import Data.Maybe (isNothing)
import Test.QuickCheck

-- * Shapes

data Colour = Black | Red | Green | Yellow | Blue | Purple | Cyan | Grey
  deriving (Eq, Bounded, Enum, Show)

type Square = Maybe Colour

-- | A geometric shape is represented as a list of lists of squares. Each square
-- can be empty or filled with a block of a specific colour.

type Row   = [Square]
data Shape = Shape [Row] deriving Eq

rows :: Shape -> [Row]
rows (Shape rs) = rs

-- * Showing shapes

showShape :: Shape -> String
showShape (Shape rows) = unlines [showRow r | r <- rows]
 where
  showRow r = [showSquare s | s <- r]
    
  showSquare Nothing      = '.'
  showSquare (Just Black) = '#' -- can change to '█' on linux/mac
  showSquare (Just Grey)  = 'g' -- can change to '▓'
  showSquare (Just c)     = head (show c)

instance Show Shape where
  show = showShape
  showList ss r = unlines (map show ss) ++ r

-- * The shapes used in the Tetris game

-- | All 7 tetrominoes (all combinations of 4 connected blocks),
-- see <https://en.wikipedia.org/wiki/Tetromino>
allShapes :: [Shape]
allShapes = [Shape (makeSquares s) | s <- shapes] 
 where
   makeSquares = map (map colour)
   colour c    = lookup c [ ('I', Red),  ('J', Grey),  ('T', Blue), ('O', Yellow)
                          , ('Z', Cyan), ('L', Green), ('S', Purple) ]
   shapes = [["I",
              "I",
              "I",
              "I"],
             [" J",
              " J",
              "JJ"],
             [" T",
              "TT",
              " T"],
             ["OO",
              "OO"],
             [" Z",
              "ZZ",
              "Z "],
             ["LL",
              " L",
              " L"],
             ["S ",
              "SS",
              " S"]]

-- * Some simple functions
-- ** A1
-- A helper funtion that returns an empty row of a given length.
emptyRow :: Int -> Row
emptyRow c = replicate c Nothing
-- A function that returns an empty shape of a given size.
emptyShape :: (Int, Int) -> Shape
emptyShape (r, c) = Shape (replicate r (emptyRow c))
-- ** A2
-- | The size (height and width) of a shape (rows x columns)
-- A function that returns the size of the shape.
shapeSize :: Shape -> (Int, Int)
shapeSize (Shape []) = (0, 0)
shapeSize (Shape (c:rc)) = (length (c:rc), length c)
-- ** A3
-- | Count how many non-empty squares a shape contains
-- A function that counts how many non-empty sqaure a shape contains.
blockCount :: Shape -> Int
blockCount (Shape rs) = length [() | Just _ <- (concat rs)]
-- * The Shape invariant
-- ** A4
-- | Shape invariant (shapes have at least one row, at least one
-- column, and are rectangular)
-- A function that checks whether the shape has expected properties.
prop_Shape :: Shape -> Bool
prop_Shape (Shape []) = False
prop_Shape (Shape (r:rs)) =
 row /= 0 && column /= 0 && all (\r' -> length r == length r') rs
 where
 (row, column) = shapeSize (Shape (r:rs))
-- * Test data generators
-- ** A5
-- A function that returns a list of all colours.
allColours :: [Colour]
allColours = [Black, Red, Green, Yellow, Blue, Purple, Cyan, Grey]
-- | A random generator for colours
-- A function that generates random colours.
genColour :: Gen Colour
genColour = elements allColours
instance Arbitrary Colour where
arbitrary = genColour
-- ** A6
-- | A random generator for shapes
-- A function that generates random shapes.
genShape :: Gen Shape
genShape = elements allShapes
instance Arbitrary Shape where
 arbitrary = genShape
-- * Transforming shapes
-- ** A7
-- | Rotate a shape 90 degrees
-- A function that rotates a shape by 90 degrees.
rotateShape :: Shape -> Shape
rotateShape (Shape rs) = Shape (transpose (map reverse rs))
-- ** A8
-- | shiftShape adds empty squares above and to the left of the shape
-- A helper function that shifts horizontally.
shiftH :: Int -> Shape -> Shape
shiftH 0 s = s
shiftH h (Shape rs) = shiftH (h-1) (Shape (map (Nothing :) rs))
-- A helper function that shifts verticaly.
shiftV :: Int -> Shape -> Shape
shiftV 0 s = s
shiftV v (Shape (r:rs)) = shiftV (v-1) (Shape (emptyRow (length r) :(r:rs)))
-- A function that shifts a shape down and right
shiftShape :: (Int, Int) -> Shape -> Shape
shiftShape (v, h) s = shiftV v (shiftH h s)
-- ** A9
-- | padShape adds empty square below and to the right of the shape
-- A helper function that adds empty square to the right of the shape.
padH :: Int -> Shape -> Shape
padH 0 h = h
padH h (Shape rs) = padH (h-1) (Shape (map ( ++ [Nothing]) rs))
-- a function that adds empty squres below the shape.
padV :: Int -> Shape -> Shape
padV 0 s = s
padV v (Shape (r:rs)) = padV (v-1) (Shape ((r:rs) ++ [emptyRow (length r)]))
-- A function that pads a shape.
padShape :: (Int, Int) -> Shape -> Shape
padShape (v, h) s = padV v (padH h s)
-- ** A10
-- | pad a shape to a given size
-- A function that pads a shape to a desired size.
padShapeTo :: (Int, Int) -> Shape -> Shape
padShapeTo (v, h) s = padShape (y, x) s
 where
 (r, c) = shapeSize s
 y = v - r
 x = h - c
-- * Comparing and combining shapes
-- ** B1
-- | Test if two shapes overlap
rowsOverlap :: Row -> Row -> Bool
rowsOverlap [] _ = False
rowsOverlap _ [] = False
rowsOverlap (r:rs) (r':rs') | r /= Nothing && r' /= Nothing = True | otherwise = rowsOverlap rs rs'

overlaps :: Shape -> Shape -> Bool
overlaps (Shape []) _ = False
overlaps _ (Shape []) = False
overlaps (Shape (s:ss)) (Shape (s':ss')) | rowsOverlap s s' = True | otherwise = overlaps (Shape ss) (Shape ss')
-- ** B2
-- | zipShapeWith, like 'zipWith' for lists
zipShapeWith :: (Square -> Square -> Square) -> Shape -> Shape -> Shape
zipShapeWith f (Shape s1) (Shape s2) = Shape (zipWith (zipWith f) s1 s2)
-- ** B3
-- | Combine two shapes. The two shapes should not overlap.
-- The resulting shape will be big enough to fit both shapes.
combine :: Shape -> Shape -> Shape
s1 `combine` s2 = zipShapeWith f s1' s2'
 where 
    (r1, c1) = shapeSize s1
    (r2, c2) = shapeSize s2
    height = max r1 r2
    width = max c1 c2 
    s1' = padShapeTo (height, width) s1
    s2' = padShapeTo (height, width) s2

    f (Just _) (Just _) = error "combine: shapes overlap!"
    f (Just c) Nothing = Just c
    f Nothing (Just c) = Just c
    f Nothing Nothing = Nothing 
-- shapeSize padShapeTo zipShapeWith