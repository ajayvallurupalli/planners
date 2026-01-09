module Components.Home.JumpMenu where

import Prelude

import CSS (column, display, em, flex, flexDirection, fontSize, height, justifyContent, pct, px, row, width)
import CSS.Common (center)
import Capability.Log (class ConsoleLog, logError)
import Components.General.DatePicker as DP
import Components.General.Flourish.Dot as FD
import Data.Date (Date)
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (class MonadAff)
import Effect.Now (nowDate)
import Effect.Unsafe (unsafePerformEffect)
import Extra.Accessibility (WithAccessibility, withAccessibility)
import Extra.CSS (alfa)
import Extra.MenuCSS (mainMenuCSS)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Store (class AppStore, Accessibility)
import Type.Proxy (Proxy(..))
import Type.Row (type (+))

_jumpMenu = Proxy :: Proxy "jumpMenu"

jumpMenu :: ∀ index action slots m
  . AppStore m => MonadAff m => Ord index => ConsoleLog m
  => index -> (Output -> action) -> H.ComponentHTML action (Slot index slots) m
jumpMenu i = HH.slot _jumpMenu i component unit

data Action = Jump | Receive (WithAccessibility Unit)

data Output = JumpTo Date

type Slot id slots = (jumpMenu :: ∀ noQuery. H.Slot noQuery Output id | slots)

type ChildSlots = DP.Slot Unit + FD.Slot Unit + ()

component :: ∀ q i m. AppStore m => MonadAff m => ConsoleLog m => H.Component q i Output m 
component = withAccessibility $ 
  H.mkComponent 
    { initialState: _.context
    , render: render
    , eval: H.mkEval 
      $ H.defaultEval 
        { handleAction = handleAction

        }

    }
  where
    handleAction Jump = do  
      dt <- H.request DP._datePicker unit DP.GetDate 
      case dt of
        Nothing -> logError "No date was gotten from the datepicker somehow"
        Just dt' -> H.raise $ JumpTo dt'
    handleAction (Receive {context}) = H.put context

render :: ∀ m. AppStore m => MonadAff m => Accessibility -> H.ComponentHTML Action ChildSlots m 
render ac =
  let 
    menuWidth = 400.0
    menuHeight = 400.0
    padding = 20.0
    borderWidth = 3.0

  in
  HH.div -- main widget column
    [ CSS.style $ mainMenuCSS ac menuWidth menuHeight borderWidth padding ]
    [ HH.div 
        [CSS.style do 
            alfa 
            fontSize $ px 30.0

            display flex 
            flexDirection row
        ]
        [HH.text "Jump to a date", FD.dot '.' 1000.0 3 unit]
    , HH.div 
      [ CSS.style do -- main content column
          width $ pct 100.0
          display flex 
          flexDirection column
      ]
      [ HH.div -- centers datePicker
          [ CSS.style do 
              width $ pct 100.0 
              display flex 
              flexDirection row 
              justifyContent center
          ] 
          [DP.datePicker_ (em 1.5) true unit (unsafePerformEffect nowDate)]
      , HH.input 
          [ HP.type_ HP.InputButton
          , HP.value "Jump!"
          , HE.onClick \_ -> Jump
          , CSS.style do 
              height $ px 50.0

              alfa
              fontSize $ px 30.0] 
      ]
    ]