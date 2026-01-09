module Data.Range
  ( High(..)
  , Low(..)
  , Point
  , Range(..)
  , distance
  , expand
  , getBottom
  , getTop
  , in'
  , intersect
  , move
  , move'
  , notin
  , range
  , within
  )
  where

import Prelude

import Data.Number (sqrt)
import Data.Tuple (Tuple(..))

type Point = Tuple Number Number

distance ∷ Point → Point → Number
distance (Tuple x1 y1) (Tuple x2 y2) = sqrt $ (x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)

within :: Number -> Point -> Point -> Boolean 
within x p = distance p >>> (_ <= x)

--super type safe
newtype High a = High a 
newtype Low a = Low a

--should only be built with smart constructor `range` to ensure ording
--but I still export the constructor so it can be pattern matched
data Range a = Range (Low a) (High a)

instance showRange :: (Show a) => Show (Range a) where
  show (Range (Low low) (High high)) = "(Range (Low " <> show low <> ") (High " <> show high <> "))"

--smart constructor, ensures first a is smallest and second a is biggest
range :: ∀ a. Ord a => a -> a -> Range a
range a b = Range (Low $ min a b) (High $ max a b)

in' :: ∀ a. Ord a => a -> Range a -> Boolean
in' a (Range (Low bottom) (High top)) = a <= top && a >= bottom

intersect :: ∀ a. Ord a => Range a -> Range a -> Boolean 
intersect a (Range (Low bottom) (High top)) = bottom `in'` a || top `in'` a

notin :: ∀ a. Ord a => a -> Range a -> Boolean
notin = not <<< in'

expand :: ∀ a. Ord a => Ring a => a -> Range a -> Range a 
expand by (Range (Low bottom) (High top)) = range (bottom - by) (top + by)

move :: ∀ a b. Ord a => (b -> a -> a) -> b -> Range a -> Range a
move adder by (Range (Low bottom) (High top)) = range (by `adder` bottom) (by `adder` top)

move' :: ∀ a. Ord a => Semiring a => a -> Range a -> Range a 
move'  = move add

getBottom :: ∀ a. Range a -> a 
getBottom (Range (Low bottom) _) = bottom

getTop :: ∀ a. Range a -> a 
getTop (Range _ (High top)) = top