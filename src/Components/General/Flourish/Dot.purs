module Components.General.Flourish.Dot where

import Prelude

import CSS (maxWidth, px)
import Data.Array (replicate)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Ord (abs)
import Data.Set (member)
import Data.String.CodeUnits (fromCharArray)
import Data.Tuple (Tuple(..), snd)
import Data.Tuple.Nested ((/\))
import Effect.Aff.Class (class MonadAff)
import Extra (mkTimer)
import Extra.Accessibility (class WithAccessibilityM, WithAccessibility, withAccessibility)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Store (Accessibility, AccessibilityOptions(..))
import Type.Proxy (Proxy(..))

_dot = Proxy :: Proxy "dot"

dot :: ∀ index action slots m. WithAccessibilityM m => MonadAff m => Ord index => Char -> Number -> Int -> index -> H.ComponentHTML action (Slot index slots) m
dot char spd num i = HH.slot_ _dot i (component char spd num) unit

data Action = Tick | Init | Final | Receive (WithAccessibility Unit)

type Output = Void

type Slot id slots = (dot ::  ∀ query. H.Slot query Output id | slots)

component :: ∀ q m. WithAccessibilityM m => MonadAff m => Char -> Number -> Int -> H.Component q Unit Output m 
component char spd num = withAccessibility $
  H.mkComponent 
    { initialState: const (num /\ Nothing)
    , render: render
    , eval: H.mkEval $ H.defaultEval 
      { handleAction = handleAction, initialize = Just Init, finalize = Just Final, receive = Just <<< Receive}
    }
  where
    render (Tuple n _) = HH.div [CSS.style do maxWidth $ px 0.0] [HH.text $ fromCharArray $ replicate (abs n) char]
    handleAction Tick  = H.modify_ \(s /\ id) -> flip Tuple id $ if s >= num then -num + 1 else s + 1
    handleAction Init  = do 
      id <- H.subscribe (mkTimer spd Tick)
      H.modify_ \(s /\ _) -> s /\ Just id
    handleAction Final = H.get >>= \(_ /\ id) -> fromMaybe (pure unit) $ H.unsubscribe <$> id
    handleAction (Receive {context}) =
      if ReducedMovement `member` context then handleAction Final 
      else whenM (H.get <#> snd <#> isNothing) (handleAction Init) -- put back if previously deleted
