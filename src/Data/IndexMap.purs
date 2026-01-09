module Data.IndexMap
  ( IndexMap(..)
  , emptyIndexMap
  , fromFoldable
  , insert
  , keys
  , swap
  , values
  )
  where

import Prelude

import Data.Array (cons)
import Data.Foldable (class Foldable, foldMap, foldl, foldr)
import Data.FoldableWithIndex (class FoldableWithIndex)
import Data.FunctorWithIndex (class FunctorWithIndex)
import Data.Newtype (class Newtype, unwrap)
import Data.Tuple (Tuple(..), fst, snd, uncurry)
import Extra (onSnd)
import Extra (swap) as A

newtype IndexMap i a = IndexMap { next :: i, map :: Array (Tuple i a), inc :: i -> i}
derive instance newtypeIndexMap :: Newtype (IndexMap i a) _  

instance foldableIndexMap :: Foldable (IndexMap i) where
  foldr f init (IndexMap { next: _, map}) = foldr (f <<< snd) init map
  foldl f init (IndexMap { next: _, map}) = foldl (flip (flip f <<< snd)) init map
  foldMap f (IndexMap { next: _, map}) = foldMap (f <<< snd) map

instance foldableWithIndexIndexMap :: FoldableWithIndex i (IndexMap i) where
  foldrWithIndex f init (IndexMap { next: _, map}) = foldr (uncurry f) init map
  foldlWithIndex f init (IndexMap { next: _, map}) = foldl (\b (Tuple i a) -> f i b a) init map
  foldMapWithIndex f (IndexMap { next: _, map}) = foldMap (uncurry f) map

instance functorIndexMap :: Functor (IndexMap i) where
  map f (IndexMap r@{map: map'}) = IndexMap $ r { map = (onSnd f) <$> map'}

instance functorWithIndexIndexMap :: FunctorWithIndex i (IndexMap i) where
  mapWithIndex f (IndexMap r@{map}) = IndexMap $ r {map = (\(Tuple i a) -> Tuple i (f i a)) <$> map} 

emptyIndexMap :: ∀ i a. i -> (i -> i) -> IndexMap i a 
emptyIndexMap i inc = IndexMap { next: i, map: [], inc }

insert :: ∀ i a. a -> IndexMap i a -> IndexMap i a 
insert a (IndexMap im) = IndexMap $ im { next = im.inc im.next, map = cons (Tuple im.next a) im.map }

fromFoldable :: ∀ f i a. Foldable f => i -> (i -> i) -> f a -> IndexMap i a
fromFoldable i inc = foldr insert (emptyIndexMap i inc)

swap :: ∀ i a. Int -> Int -> IndexMap i a -> IndexMap i a 
swap x y (IndexMap im) = IndexMap $ im { map = A.swap x y im.map}

values :: ∀ i a. IndexMap i a -> Array a 
values = unwrap >>> _.map >>> (map snd)

keys :: ∀ i a. IndexMap i a -> Array i 
keys = unwrap >>> _.map >>> (map fst)