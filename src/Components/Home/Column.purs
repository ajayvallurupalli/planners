module Components.Home.Column where

import Prelude

import CSS (alignItems, backgroundColor, border, display, flex, flexDirection, graytone, height, marginBottom, marginLeft, marginRight, marginTop, pct, px, rowReverse, solid, width)
import CSS.Common (center)
import CSS.Overflow (overflowAuto, overflowY)
import Capability.Log (class ConsoleLog, logDebug)
import Components.GenericWidget as GW
import Components.Widgets.Widgets (allWidgets)
import Data.Array (reverse)
import Data.Array as A
import Data.FunctorWithIndex (mapWithIndex)
import Data.IndexMap (IndexMap, fromFoldable, insert, keys)
import Data.List.NonEmpty (head, tail)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (modify)
import Data.Palette (colors)
import Data.Traversable (sequence)
import Data.Tuple (Tuple, snd)
import Data.Tuple.Nested ((/\))
import Data.Unity (GenericStar, Query(..), Solar(..))
import Effect.Class (class MonadEffect)
import Extra (fromFoldable', onSnd)
import Extra.Accessibility (class WithAccessibilityM, WithAccessibility, withAccessibility)
import Extra.CSS (at, centerRowX, centerRowXY, centerRowY)
import Halogen (Component, ComponentHTML, Slot, defaultEval, get, mkComponent, mkEval, modify_, raise, request) as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Query (tellAll) as H
import Store (Accessibility)
import Type.Proxy (Proxy(..))
import Type.Row (type (+))
 
{-
Thereis an issue with indexing, which I think will become worse then I try to do dragging
maybe instead of nonEmptyList it should be Map (Index) (Ord a, GS) so that they are indexed by index 
but sorted by ord a
though that might be overkill
-}

_column = Proxy :: Proxy "column"

class (MonadEffect m, ConsoleLog m, WithAccessibilityM m) <= MonadConstraints m
instance (MonadEffect m, ConsoleLog m, WithAccessibilityM m) => MonadConstraints m

column :: ∀ index action slots m. MonadConstraints m => Ord index => index -> Input -> (Output -> action) -> H.ComponentHTML action (Slot index slots) m
column i input = HH.slot _column i (component input.sol) input

-- Initialize is currently unused
data Action = Close | Initialize | Toggle | RegisterDrag Int | Add AddStep 

data AddStep = StartAdd | AddGeneric GenericStar

data Output = CloseO Solar

type Input = { sol :: Solar, width :: Number, height :: Number, x :: Number, y :: Number }
type State = Tuple Accessibility
            { head :: GenericStar, rest :: IndexMap Int GenericStar
             , width :: Number, height :: Number, x :: Number, y :: Number, editing :: Boolean, adding :: Boolean }

type Slot id slots = (column ::  ∀ query. H.Slot query Output id | slots)

type ChildSlots = GW.Slot Int + ()

initialState :: WithAccessibility Input -> State
initialState { context, input: {sol: (Solar sol), width, height, x, y} } = 
  context /\ { head: head sol.stars, rest: fromFoldable 0 (_ + 1) (tail sol.stars), width, height, x, y, editing: false, adding: false}

component :: ∀ q m. MonadConstraints m => Solar -> H.Component q Input Output m 
component og = withAccessibility $
  H.mkComponent 
    { initialState
    , render
    , eval: H.mkEval $ H.defaultEval 
      { handleAction = handleAction
      , finalize = Just Close
      }
    }
  where
    revive :: GenericStar -> Array GenericStar -> Solar
    revive top rest = modify (\nt -> nt { stars = fromFoldable' top rest}) og

    handleAction = case _ of 
      Close -> do 
        (_ /\ { head, rest }) <- H.get --todo
        head' <- (H.request GW._genericWidget (-1) GetContents)
        rest' <- sequence $ (keys rest) <#> \x -> H.request GW._genericWidget x GetContents
        logDebug "Column: Closing with new state"
        H.raise $ CloseO $ revive (fromMaybe head head') (fromMaybe (A.fromFoldable rest) (sequence rest'))

      Initialize -> do 
        pure unit
      
      Toggle -> do 
        { editing } <- H.get <#> snd
        H.modify_ $ onSnd \s -> s { editing = not editing, adding = false } 
        if editing then do 
          H.tellAll GW._genericWidget Freeze 
        else
          H.tellAll GW._genericWidget UnFreeze

      RegisterDrag i -> do 
        logDebug $ show i

      Add StartAdd -> H.modify_ $ onSnd \s -> s { adding = true }
      Add (AddGeneric gs) -> do --maybe I do need to use lenses?
        {editing} <- H.get <#> snd
        H.modify_ $ onSnd \s -> s { rest = insert gs s.rest , adding = false}
        when editing $ H.tellAll GW._genericWidget UnFreeze



render :: ∀ m. MonadEffect m => State -> H.ComponentHTML Action ChildSlots m
render (ac /\ state) = 
  HH.div 
  [ CSS.style do 
      at {height: state.height, width: state.width, x: state.x, y: state.y} 
      border solid (px 1.0) (colors ac).generalMenu.border
      overflowY overflowAuto
      backgroundColor $ (colors ac).generalMenu.background
  ] 
  [options, top state.head, HH.hr_, rest state.rest, if state.editing then add else HH.div_ []]
    where
      options = HH.div 
        [ CSS.style do 
            display flex 
            flexDirection rowReverse
            alignItems center 
            marginBottom $ px 10.0 ] 
        [ HH.button [HE.onClick \_ -> Close] [HH.text "Close"]
        , HH.button [HE.onClick \_ -> Toggle] [HH.text "Edit"]
        ]
      addGenericStar g = HH.button [HE.onClick \_ -> Add $ AddGeneric g.state] [HH.text g.name]
      add = HH.div 
        [ CSS.style do centerRowXY
        ] $ 
          if state.adding then 
            map addGenericStar allWidgets
          else [HH.button [HE.onClick \_ -> Add StartAdd] [HH.text "Add"]]
      line = HH.div 
        [ CSS.style do 
            width $ px 9.0 
            height $ px 0.1
            border solid (px 1.0) (graytone 0.5)
            marginBottom (px 1.0)
            marginTop (px 1.0)
        ] []
      drag = HH.div [CSS.style $ width $ px 0.0] [line, line, line]
      wrap i x = HH.div 
        [ CSS.style do 
            centerRowY
            marginLeft $ px 5.0
            marginRight $ px 5.0
            marginBottom $ px 20.0
        , HP.draggable state.editing
        , HE.onDragStart \_ -> RegisterDrag i
        ] $ [if state.editing then drag else HH.div_ []] <> [x]
      centerWrap = HH.div 
        [ CSS.style do 
            centerRowX 
            width (pct 100.0)
        ] <<< A.singleton
      wrapGeneric i x = wrap i $ centerWrap $ GW.genericWidget i x -- boring
      top star = wrap (-1) $ centerWrap $ GW.genericWidget (-1) star
      rest stars = HH.div_ $ reverse $ A.fromFoldable $ mapWithIndex wrapGeneric stars
