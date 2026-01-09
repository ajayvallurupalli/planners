module Extra
  ( (<##>)
  , (<$$>)
  , (<@@>)
  , abrWeek
  , addMaterialIcons
  , biflap
  , bimap'
  , bimapFlipped'
  , contentEditable
  , fromFoldable'
  , isBodyActive
  , isMac
  , mkTimer
  , onContextMenu
  , onFst
  , onSnd
  , parseDate
  , prettyDate
  , prettyDate'
  , prettyDateFull
  , prettyDateFull'
  , prettyDateTime
  , swap
  , targetEventValue
  , value
  )
  where

import Prelude

import Control.Monad.Rec.Class (forever)
import Data.Array (intercalate, sort, take)
import Data.Bifunctor (class Bifunctor, bimap)
import Data.DateTime (Date, DateTime(..), Month(..), Weekday(..), Year, date, day, exactDate, hour, minute, month, year)
import Data.Enum (class BoundedEnum, fromEnum, succ, toEnum)
import Data.Foldable (class Foldable)
import Data.Function (applyFlipped)
import Data.Function.Uncurried (Fn3, runFn3)
import Data.Int (fromString)
import Data.List.NonEmpty (NonEmptyList, cons, fromFoldable)
import Data.List.NonEmpty (singleton) as NEL
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split, toLower)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.Tuple (Tuple(..))
import Data.Typelevel.Undefined (undefined)
import Data.Unity (Happening(..))
import Debug (spy)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay, error, forkAff, killFiber, launchAff, launchAff_)
import Effect.Class (liftEffect)
import Halogen.HTML (AttrName(..), IProp)
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties (attr)
import Halogen.HTML.Properties as HP
import Halogen.Subscription as HS
import Web.Event.Event (EventType(..))
import Web.Event.Internal.Types (Event)
import Web.HTML (HTMLElement)

onContextMenu :: forall r i. (Event -> i) -> HP.IProp (onContextMenu :: Event | r) i
onContextMenu = HE.handler (EventType "contextmenu")

contentEditable :: forall r i. Boolean -> IProp r i
contentEditable = attr (AttrName "contenteditable") <<< show

bimap' :: ∀ bf a b. Bifunctor bf => (a -> b) -> bf a a -> bf b b 
bimap' f = bimap f f

bimapFlipped' :: forall bf a b. Bifunctor bf => bf a a -> (a -> b) -> bf b b
bimapFlipped' = flip bimap'

infixl 4 bimap' as <$$>
infixl 1 bimapFlipped' as <##>

biflap :: ∀ bf a b. Bifunctor bf => bf (a -> b) (a -> b) -> a -> bf b b
biflap ff a = bimap' ((#) a) ff

infixl 4 biflap as <@@>

--poor mans lens
onFst :: ∀ a b c. (a -> c) -> Tuple a b -> Tuple c b 
onFst f (Tuple a b) = Tuple (f a) b

onSnd :: ∀ a b c. (b -> c) -> Tuple a b -> Tuple a c 
onSnd f (Tuple a b) = Tuple a (f b)

foreign import targetEventValue :: Event -> String

-- export uncurried
foreign import _arraySwap :: ∀ a. Fn3 Int Int (Array a) (Array a)

swap :: ∀ a. Int -> Int -> (Array a) -> (Array a)
swap = runFn3 _arraySwap

fromFoldable' :: ∀ f a. Foldable f => a -> f a -> NonEmptyList a 
fromFoldable' a fa = 
  case fromFoldable fa of 
    Nothing -> NEL.singleton a 
    Just x -> cons a x 

abrMonth :: Month -> String 
abrMonth January = "Jan"
abrMonth February = "Feb"
abrMonth March = "Mar"
abrMonth April = "Apr"
abrMonth May = "May"
abrMonth June = "Jun"
abrMonth July = "Jul"
abrMonth August = "Aug"
abrMonth September = "Sep"
abrMonth October = "Oct"
abrMonth November = "Nov"
abrMonth December = "Dec"

abrWeek :: Weekday -> String 
abrWeek = show >>> toCharArray >>> take 2 >>> fromCharArray

prettyDateTime :: Happening -> String 
prettyDateTime (At (DateTime dt time)) = m <> ". " <> d <> " " <>  h <> ":" <> mi
  where 
    m = abrMonth $ month dt
    d = show $ fromEnum $ day dt
    h = show $ fromEnum $ hour time
    showMi x = if x < 10 then "0" <> show x else show x 
    mi = showMi $ fromEnum $ minute time
prettyDateTime (During _) = undefined

prettyDate :: Date -> String 
prettyDate dt = m <> " " <> d <> ", " <> y 
  where 
    m = abrMonth $ month dt 
    d = show $ fromEnum $ day dt
    y = show $ fromEnum $ year dt -- don't ask how year is a bounded enum

prettyDate' :: DateTime -> String
prettyDate' = date >>> prettyDate

prettyDateFull :: Date -> String 
prettyDateFull dt = m <> " " <> d <> ", " <> y 
  where 
    m = show $ month dt 
    d = show $ fromEnum $ day dt
    y = show $ fromEnum $ year dt -- don't ask how year is a bounded enum

prettyDateFull' :: DateTime -> String 
prettyDateFull' = date >>> prettyDateFull

foreign import _addMaterialIcons :: String -> Effect Unit

addMaterialIcons :: Array String -> Effect Unit 
addMaterialIcons names = toLower <$> names # sort # intercalate ","  # _addMaterialIcons

foreign import isBodyActive :: Effect Boolean

foreign import isMac :: Effect Boolean

foreign import value :: HTMLElement -> String

parseDate :: String -> Maybe Date 
parseDate str = case split (Pattern "-") str of
  [year, month, day] -> join $ exactDate <$> (toEnum =<< (fromString year)) <*> (toEnum =<< (fromString month)) <*> (toEnum =<< (fromString day))
  _                  -> Nothing

mkTimer :: forall a. Number -> a -> HS.Emitter a
mkTimer spd action = HS.makeEmitter \push -> do
  -- Start the timer loop in a fiber
  fiber <- launchAff $ forever do 
    delay $ Milliseconds spd
    liftEffect $ push action

  -- Return the cleanup action: killing the fiber
  pure $ launchAff_ $ killFiber (error "Timer unsubscribed") fiber
