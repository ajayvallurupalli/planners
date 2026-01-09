module Data.History
  ( Counted
  , History
  , force
  , get
  , unCounted
  , length
  , mkCounted
  , mkHistory
  , redo
  , undo
  , update
  )
  where

import Prelude

import Data.List (List(..), foldl, uncons)
import Data.List (length) as L
import Data.Maybe (Maybe(..))

newtype History s = History {transformations :: List (s -> s), value :: s, undos :: List (s -> s)}

instance showHistory :: (Show s) => Show (History s) where
  show h@(History {value, undos}) = 
    "[History: " <> show value <> " ~ " <> show (get h) <> 
      " by " <> show (length h) <> " transformations - " <> show (L.length undos) <> " undos.]"

mkHistory :: ∀ s. s -> History s
mkHistory s = History {transformations: Nil, value: s, undos: Nil}

get :: ∀ s. History s -> s 
get (History s) = foldl compose identity s.transformations $ s.value

force :: ∀ s. History s -> History s 
force (History h) = History $ h {undos = Nil} 

--when pushing, we delete undos, since it would only make sense under the context of the previous
--you could implement a tree structure, or you could not implement a tree structure
update :: ∀ s. History s -> (s -> s) -> History s 
update (History s) f = History $ s { transformations = Cons f s.transformations, undos = Nil} 

undo :: ∀ s. History s -> History s 
undo (History s) = case uncons s.transformations of
  Nothing -> (History s)
  Just t -> History $ s { transformations = t.tail, undos = Cons t.head s.undos }

redo :: ∀ s. History s -> History s 
redo (History s) = case uncons s.undos of
  Nothing -> (History s) 
  Just t -> History $ s { undos = t.tail, transformations = Cons t.head s.transformations}

length :: ∀ s. History s -> Int 
length (History s) = L.length s.transformations

--identity functor with a count that is incremented whenever the value changes
--this way an Eq instance can be made based on the number of count
--it's not true equality for obvious reasons, but its enough for Halogen-Store's SelectEq
newtype Counted a = Counted {count :: Int, val :: a}

mkCounted :: ∀ a. a -> Counted a 
mkCounted a = Counted { count: 0, val: a}

unCounted :: ∀ a. Counted a -> a 
unCounted (Counted a) = a.val

instance eqCounted :: Eq (Counted a) where
  eq (Counted a) (Counted b) = a.count == b.count

instance functorCounted :: Functor Counted where
   map f (Counted c) = Counted $ c { count = c.count + 1, val = f c.val}

instance showCounted :: (Show a) => Show (Counted a) where
  show (Counted c) = "[Counted " <> show c.val <> " after " <> show c.count <> " transformations]"