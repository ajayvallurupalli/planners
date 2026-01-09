module Components.General.Spantry
  ( Action(..)
  , Input
  , Query(..)
  , Slot
  , State
  , component
  , spantry
  , spantry'
  )
  where

import Prelude

import CSS (px, width)
import Data.Maybe (Maybe(..))
import Data.String (length)
import Data.Symbol (class IsSymbol)
import Effect.Class (class MonadEffect)
import Extra (targetEventValue)
import Extra.CSS (editable)
import Halogen (RefLabel(..), getHTMLElementRef, liftEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties (InputType(..))
import Halogen.HTML.Properties (class_, disabled, id, ref, type_, value) as HP
import Prim.Row (class Cons)
import Type.Proxy (Proxy)
import Web.DOM.Node (setTextContent)
import Web.HTML.HTMLElement (HTMLElement, offsetWidth, toNode)

{-
Todo: make the evil fixpoint into an initializer. I think it will still be evil since either the starting value   
      will be undefined or there will be a unsafePartial $ fromJust every call to it 
      or i guess just a "this will never happen"
      nevermind the fixpoint is necessary because the intialize happens before rendering
      so either unsafePartial fromJust or fixpoint
-}

type Input t = {editing :: Boolean, label :: t}
type State t = {editing :: Boolean, label :: t, newLabel :: String, width :: Number, sizer :: Maybe HTMLElement}

data Action t = ChangeLabel String | Receive (Input t) | Force | Resize

data Query t a = GetLabel (t -> a) 

-- (String -> Maybe type_) is a parser for type_, like fromString
--spantry' :: ∀ type_ action index slots m. Show type_ => Ord index => (String -> Maybe type_) -> index -> (Input type_) -> H.ComponentHTML action (Slot type_ index slots) m
spantry' :: forall action slots m label index ex type_
  .  Cons label (Slot type_ index) ex slots 
  => IsSymbol label => Ord index => Show type_ 
  => MonadEffect m
  => Proxy label -> type_ -> (String -> Maybe type_) -> index -> (Input type_)
  -> H.ComponentHTML action slots m 
spantry' proxy placeholder from i = spantry proxy placeholder show from i

--in case you want your own show. really useful for strings ironically since show adds quotes
spantry :: forall action slots m label index ex type_
  .  Cons label (Slot type_ index) ex slots 
  => IsSymbol label => Ord index => Show type_ 
  => MonadEffect m
  => Proxy label -> type_ -> (type_ -> String) -> (String -> Maybe type_) -> index -> (Input type_)
  -> H.ComponentHTML action slots m 
spantry proxy placeholder to from i = HH.slot_ proxy i (component placeholder to from)

type Slot t id = H.Slot (Query t) Void id

component :: ∀ o m t. MonadEffect m => t -> (t -> String) -> (String -> Maybe t) -> H.Component (Query t) (Input t) o m 
component placeholder to from = 
  H.mkComponent 
    { initialState
    , render
    , eval: H.mkEval $ H.defaultEval 
      { handleAction = handleAction
      , handleQuery = handleQuery 
      , receive = Just <<< Receive
      , initialize = Just Resize
      }
    }
  where
    initialState {editing, label} = {editing: editing, label: label, newLabel: to label, width: 0.0, sizer: Nothing }
    render state = 
        HH.div_ 
          [ HH.input 
            [ HP.class_ $ H.ClassName "autosize-input"
            , HP.type_ InputText, HP.value state.newLabel
            , HE.onInput $ ChangeLabel <<< targetEventValue
            , HP.disabled $ not state.editing
            , HE.onFocusOut \_ -> Force
            , CSS.style do 
                width $ px state.width
                editable state.editing
            ]
          , HH.span [HP.ref $ RefLabel "input-sizer", HP.id "input-sizer"] []
        
          ] 


    handleAction (ChangeLabel new) | length new < 20 = (H.modify_ \s -> s { newLabel = new }) *> handleAction Resize
    handleAction (ChangeLabel new) = (H.modify_ \s -> s { newLabel = new }) -- if the length is too long we don't bother resizing, since it will be deleted anyway
    handleAction (Receive input)   = (H.put $ initialState input) *> handleAction Resize
    handleAction (Force)           = do --needs the do because wierd syntax
      H.modify_ \s -> 
        if s.newLabel == "" then s { label = placeholder, newLabel = to placeholder}
        else if length s.newLabel > 20 then s { newLabel = to s.label }
        else case from s.newLabel of 
            Nothing -> s { newLabel = to s.label }
            Just new -> s { label = new }
      *> handleAction Resize

    handleAction (Resize) = do
      { newLabel, sizer } <- H.get
      case sizer of 
        Nothing -> --this is probably evil but it will either work or blow up the computer. Basically a weird fixpoint so that I don't unsafe 
          ((getHTMLElementRef $ RefLabel "input-sizer") >>= \x -> H.modify_ \s -> s { sizer = x}) 
          *> handleAction Resize
        Just sizer' -> do
          liftEffect $ setTextContent newLabel (toNode sizer')
          width <- liftEffect $ offsetWidth sizer'
          H.modify_ \s -> s { width = width + 5.0 } -- + 5.0 is arbitary extra margin

    handleQuery :: ∀ a. Query t a -> H.HalogenM (State t) (Action t) () o m (Maybe a) -- need type or else it leaves scope idk why
    handleQuery (GetLabel reply) = do 
      handleAction Force 
      {label} <- H.get
      pure $ Just $ reply label
