module Data.Hide where

--literally just the identity functor but it has a trivial show instance

import Prelude

import Control.Alt (class Alt)
import Control.Comonad (class Comonad)
import Control.Extend (class Extend)
import Control.Lazy (class Lazy)
import Data.Eq (class Eq1)
import Data.Functor.Invariant (class Invariant, imapF)
import Data.Newtype (class Newtype)
import Data.Ord (class Ord1)

newtype Hide a = Hide a 

-- You don't have to name them?????
derive instance Newtype (Hide a) _
derive instance Functor Hide 
derive newtype instance Eq a => Eq (Hide a)
derive newtype instance Ord a => Ord (Hide a)
derive newtype instance Bounded a => Bounded (Hide a)
derive newtype instance HeytingAlgebra a => HeytingAlgebra (Hide a)
derive newtype instance BooleanAlgebra a => BooleanAlgebra (Hide a)
derive newtype instance Semigroup a => Semigroup (Hide a)
derive newtype instance Monoid a => Monoid (Hide a)
derive newtype instance Semiring a => Semiring (Hide a)
derive newtype instance EuclideanRing a => EuclideanRing (Hide a)
derive newtype instance Ring a => Ring (Hide a)
derive newtype instance CommutativeRing a => CommutativeRing (Hide a)
derive newtype instance Lazy a => Lazy (Hide a)
derive instance Eq1 Hide
derive instance Ord1 Hide

instance Alt Hide where
  alt x _ = x

instance Apply Hide where
  apply (Hide f) (Hide x) = Hide (f x)

instance Applicative Hide where
  pure = Hide

instance Bind Hide where
  bind (Hide m) f = f m

instance Monad Hide

instance Extend Hide where
  extend f m = Hide (f m)

instance Comonad Hide where
  extract (Hide x) = x

-- trivial show instance, so that this newtype can be used to wrap 
-- types that cannot be shown
instance Show (Hide a) where
  show _ = "(Hide ?)"