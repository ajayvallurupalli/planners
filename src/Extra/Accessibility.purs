module Extra.Accessibility where

import Prelude

import Color (Color)
import Color as C
import Data.Set (member)
import Effect.Class (class MonadEffect)
import Halogen as H
import Halogen.Store.Connect (Connected, connect)
import Halogen.Store.Select (Selector, selectEq)
import Store (class AppStore, Accessibility, AccessibilityOptions(..), Store)

rgba :: Accessibility -> Int -> Int -> Int -> Number -> Color 
rgba ac r g b a = if ReducedTransparency `member` ac then C.rgba r g b 1.0 else C.rgba r g b a

select :: Selector Store Accessibility 
select = selectEq _.accessibility

withAccessibility :: forall query input output m
  .  MonadEffect m => AppStore m 
  => H.Component query (Connected Accessibility input) output m 
  -> H.Component query input output m
withAccessibility = connect select

type WithAccessibility i = Connected Accessibility i

-- classes synonym for those needed for selector
class (AppStore m, MonadEffect m) <= WithAccessibilityM m
instance (AppStore m, MonadEffect m) => WithAccessibilityM m