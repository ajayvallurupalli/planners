module Components.Widgets.Counter where

import Prelude

import CSS (display, flex, flexDirection, marginRight, px, row)
import Components.General.Spantry as Spantry
import Data.Int (fromString)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Icon (Icon, blackIcon)
import Data.Unity (class Star, class Widget, Query(..))
import Effect.Class (class MonadEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties (disabled) as HP
import Type.Proxy (Proxy(..))

newtype State = State { count :: Int, label :: String, frozen :: Boolean }

data Action 
  = Increment 
  | Decrement 
  | Update (State -> State)

type ChildSlots = (spantryString :: Spantry.Slot String Unit, spantryInt :: Spantry.Slot Int Unit)

component :: ∀ o m. MonadEffect m => H.Component (Query State) State o m 
component = 
  H.mkComponent 
    { initialState: identity
    , render 
    , eval: H.mkEval $ H.defaultEval 
      { handleAction = handleAction
      , handleQuery = handleQuery 
      }
    }

render :: ∀ m. MonadEffect m => State -> H.ComponentHTML Action ChildSlots m
render (State state) = 
  HH.div 
    [ CSS.style do 
        display flex
        flexDirection row
    ] 
    [ HH.button [ HE.onClick \_ -> Increment] [HH.text "+"]
    , HH.div [ CSS.style do marginRight $ px 10.0]
        [Spantry.spantry (Proxy :: Proxy "spantryString") "" identity Just unit { editing: not state.frozen, label: state.label }]
    , Spantry.spantry (Proxy :: Proxy "spantryInt") 0 show fromString unit { editing: not state.frozen, label: state.count }
    , HH.button [ HE.onClick \_ -> Decrement, HP.disabled $ state.count <= 0] [HH.text "-"]
    ]
          
update :: ∀ o m. H.HalogenM State Action ChildSlots o m Unit 
update = handleAction $ Update identity

handleAction :: ∀ o m. Action -> H.HalogenM State Action ChildSlots o m Unit
handleAction = case _ of
  Increment -> handleAction $ Update \(State s) -> State $ s { count = s.count + 1 }
  Decrement -> handleAction $ Update \(State s) -> State $ s { count = s.count - 1 }
  Update updater -> do 
    newCount <- H.request (Proxy :: Proxy "spantryInt") unit Spantry.GetLabel
    newLabel <- H.request (Proxy :: Proxy "spantryString") unit Spantry.GetLabel
    H.modify_ \(State s) -> updater $ State $ s { label = fromMaybe s.label newLabel, count = fromMaybe s.count newCount }

handleQuery :: ∀ a o m. Query State a -> H.HalogenM State Action ChildSlots o m (Maybe a)
handleQuery = case _ of
  GetContents a -> do 
    update
    (State state) <- H.get
    pure $ Just $ a (State state)
  Freeze a -> do
    update
    H.modify_ \(State s) -> State $ s { frozen = true }
    pure $ Just a
  UnFreeze a -> do 
    update
    (H.modify_ \(State s) -> State $ s { frozen = false  })
    (pure $ Just a)

emptyState :: State
emptyState = State $ { count: 0, label: "Counter", frozen: true }

instance widgetCounter :: Widget State where 
  component = const component
  getContents = const GetContents

name :: String 
name = "Counter"

icon :: Icon 
icon = blackIcon

instance starCounter :: Star State