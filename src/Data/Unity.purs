module Data.Unity where

import Data.Map (Map)
import Prelude

import Data.DateTime (DateTime)
import Data.List.NonEmpty as NEL
import Data.List.Types (NonEmptyList)
import Data.Newtype (class Newtype, over)
import Data.Icon (Icon)
import Data.Range (Range)
import Effect.Class (class MonadEffect)
import Halogen as H

data Query state a
  = GetContents (state -> a)
  | Freeze a
  | UnFreeze a

class Widget state where 
  component :: ∀ o m. MonadEffect m => state -> H.Component (Query state) state o m
  getContents :: state -> H.Request (Query state) state

-- this is used to divide requirements into multiple classes
class (Widget state) <= Star state

--there's no way this works
type MapGenericStar result = (forall state. Star state => state -> result)

newtype GenericStar = GenericStar 
  (forall result. MapGenericStar result -> result)

mkGenericStar :: MapGenericStar GenericStar 
mkGenericStar state = GenericStar \get -> get state

runGenericStar :: ∀ result. MapGenericStar result -> GenericStar -> result 
runGenericStar f (GenericStar s) = s f

data Happening 
  = At DateTime
  | During (Range DateTime)

instance showHappening :: Show Happening where
  show (At dt) = "(" <> "Happening at " <> show dt <> ")"
  show (During rng) = "(" <> "Happening during " <> show rng <> ")"



newtype Index = Index Int
derive instance newtypeIndex :: Newtype Index _ 
derive instance eqIndex :: Eq Index 
derive instance ordIndex :: Ord Index 
instance showIndex :: Show Index where
  show (Index i) = "(Index" <> show i <> ")"

inc :: Index -> Index 
inc = over Index (_ + 1)

newtype Solar = Solar 
  { stars :: NonEmptyList GenericStar
  , date :: Happening
  , photo :: Icon --repeated in Galaxy but I think it will make it easier overall, but maybe change if syncing is annoying
  , name  :: String
  , pos   :: Number }

derive instance newtypeSolar :: Newtype Solar _
instance showSolar :: Show Solar where
  show (Solar s) = "(Solar " <> (show $ {stars: NEL.length s.stars, date: s.date, photo: s.photo, name: s.name, pos: s.pos}) <> ")"--unwraps as a record

mkSolar :: String -> Happening -> Icon -> Number -> GenericStar -> Solar 
mkSolar name date photo pos genericStar = Solar { stars: NEL.singleton genericStar, name , date, photo, pos }

type Preview = {date :: Happening, photo :: Icon, pos :: Number}
getPreview :: Solar -> Preview
getPreview (Solar s) = {date: s.date, photo: s.photo, pos: s.pos}

newtype Galaxy = Galaxy {next :: Index, galaxy :: Map Index Solar}
derive instance newtypeGalaxy :: Newtype Galaxy _