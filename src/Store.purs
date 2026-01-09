module Store
  ( Accessibility
  , AccessibilityOptions(..)
  , Action(..)
  , LogLevel(..)
  , Reducer
  , SolarMap
  , Store
  , addSolar'
  , class AppStore
  , deleteSolar'
  , ifDebug
  , reduce
  , updateSolar'
  )
  where

import Prelude

import Capability.Solar (class PutSolar, Result, addSolar, deleteSolar, updateSolar)
import Data.Functor (voidRight)
import Data.History (Counted)
import Data.Map (Map, delete, insert)
import Data.Set (Set)
import Data.Traversable (sequence)
import Data.Tuple (Tuple, uncurry)
import Data.Typelevel.Undefined (undefined)
import Data.Unity (Index, Preview, Solar)
import Halogen (HalogenM)
import Halogen.Store.Monad (class MonadStore, getStore, updateStore)

data LogLevel = Development | Production
instance showLogLevel :: Show LogLevel where
  show Development = "Development"
  show Production = "Production"

data AccessibilityOptions = ReducedMovement | ReducedTransparency
derive instance Eq AccessibilityOptions
derive instance Ord AccessibilityOptions
instance Show AccessibilityOptions where
  show ReducedMovement = "ReducedMovement"
  show ReducedTransparency = "ReducedTransparency"

type Accessibility = Set AccessibilityOptions

data Action 
  = UpdateSolar (Tuple Index Preview) 
  | DeleteSolar Index 
  | NewSettings Accessibility

type SolarMap = Map Index Preview

type Reducer = Store -> Action -> Store

reduce :: Reducer 
reduce store@{solarMap: sm} = case _ of 
  UpdateSolar t -> store {solarMap = sm <#> (uncurry insert $ t)}
  DeleteSolar i -> store {solarMap = sm <#> delete i}
  NewSettings s -> store {accessibility = s}


type Store = 
  { logLevel :: LogLevel
  , solarMap :: Counted SolarMap
  , accessibility :: Accessibility }

class (MonadStore Action Store m) <= AppStore m
instance appStoreHalogenM :: (AppStore m) => AppStore (HalogenM st act slots msg m)

ifDebug :: ∀ m. AppStore m => (Unit -> m Unit) -> m Unit
ifDebug run = do
  { logLevel } <- getStore
  case logLevel of 
    Development -> pure unit 
    Production -> run unit

--                  cinema 
liftSolarStore :: ∀ m a err. AppStore m => (a -> m (Result err (Tuple Index Preview))) -> (a -> m (Result err Unit)) 
liftSolarStore f = f >=> sequence <<< (map $ updateStore <<< UpdateSolar)

-- this is so stupid
--triple functor deep pure
--idk why i even wrote this
-- pure3 :: ∀ a f g h i. Functor f => Functor g => Functor h => Applicative i => (f (g (h a))) -> (f (g (h (i a))))
-- pure3 f = f <#> \g -> g <#> (\h -> h <#> pure)
--and triple deep empty
-- empty3 :: ∀ a b f g h i. Functor f => Functor g => Functor h => Plus i => (f (g (h a))) -> (f (g (h (i b))))
-- empty3 f = f <#> \g -> g <#> (\h -> h <#> const empty)

-- these functions run the associated PutSolar function, then update the store and return unit
-- so instead of manually keeping track of state, just subscribe to store and let it update for you
addSolar' :: forall m err. AppStore m => PutSolar err m => Solar -> m (Result err Unit)
addSolar' = liftSolarStore addSolar

updateSolar' :: forall m err. AppStore m => PutSolar err m => Index -> Solar -> m (Result err Unit)
updateSolar' i = liftSolarStore $ updateSolar i

deleteSolar' :: forall m err. AppStore m => PutSolar err m => Index -> m (Result err Unit)
deleteSolar' i = deleteSolar i >>= sequence <<< voidRight (updateStore (DeleteSolar i)) 
  -- if its a success then its safe to delete the index, so we only care about the deleteSolar i for the res, the Unit is obviously pointless