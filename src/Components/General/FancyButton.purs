module Components.General.FancyButton
  ( Slot
  , _fancyButton
  , component
  , fancyButton
  )
  where

import Prelude

import CSS (absolute, alignItems, backgroundColor, black, color, display, easeIn, easeOut, em, flex, flexDirection, fontSize, height, inlineFlex, justifyContent, marginLeft, marginRight, maxWidth, minWidth, opacity, position, px, row, sec, textWhitespace, transition, white, whitespaceNoWrap)
import CSS.Common (center)
import CSS.Overflow (hidden, overflow)
import Data.Icon (Icon, iconInlay)
import Data.Maybe (Maybe(..), isNothing)
import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff)
import Extra.CSS (borderRadius')
import Halogen (liftAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Type.Proxy (Proxy(..))

data Action = Click | Enter | Exit 

data State = Short | Expanded
derive instance Eq State

_fancyButton = Proxy :: Proxy "fancyButton"

fancyButton 
  :: ∀ index slots action m
  .  Ord index => MonadAff m
  => action -> Icon -> String -> Boolean -> Number -> index -> H.ComponentHTML action (Slot action index slots) m
fancyButton action icon' label expand size index = HH.slot _fancyButton index (component action icon' label expand size) unit identity

type Slot action id slots = (fancyButton :: ∀ q. H.Slot q action id | slots)

component :: ∀ action q i m
  .  MonadAff m
  => action -> Icon -> String -> Boolean -> Number 
  -> H.Component q i action m 
component action icon' label expand size = 
  H.mkComponent 
    { initialState: const $ Just Short
    , render: render
    , eval: H.mkEval $ H.defaultEval 
      { handleAction = handleAction
      }
    }

  where

    isShort (Just Expanded) = false 
    isShort _ = true 

    isExpanded = not <<< isShort

    iconHtml state = 
      HH.div 
        [ CSS.style do 
            position absolute
            display inlineFlex
            justifyContent center
            alignItems center
            opacity $ if isExpanded state then 0.0 else 1.0 
            transition "opacity" (sec 0.5) easeIn $ 
              if isExpanded state then sec 0.1 else sec 1.6 -- waits until resizes to reappear
        ]  
        [iconInlay size icon']

    labelHtml state =        
      HH.div 
        [ CSS.style do 
            display flex
            flexDirection row
            justifyContent center
            fontSize $ px 20.0
            
            marginLeft $ px 25.0 
            marginRight $ px 25.0 
            
            opacity $ if isExpanded state then 1.0 else 0.0 
            transition "opacity" (sec 0.4) easeOut (sec 0.4)
        ] 
      [ HH.text label ]
      

    render state = 
      HH.div 
        ([HE.onClick \_ -> Click] <> 
          if expand then [HE.onMouseEnter \_ -> Enter, HE.onMouseLeave \_ -> Exit] else [])
        [ HH.div 
            [ CSS.style do 
                display inlineFlex 
                alignItems center 
                justifyContent center

                minWidth $ px size 
                maxWidth $ if isShort state then px size else em 20.0 
                
                transition "max-width" (sec 2.0) easeOut (sec 0.2)
                
                height $ px size
                borderRadius' $ px $ size / 2.0
                backgroundColor black
                color white
                overflow hidden
                textWhitespace whitespaceNoWrap      
            , HP.class_ $ H.ClassName "not-selectable"
            ] [iconHtml state, labelHtml state]

        ]

    handleAction Click = H.raise action 
    handleAction Exit = H.put $ Just Short
    handleAction Enter  = do 
      H.put $ Nothing
      liftAff $ delay $ Milliseconds 750.0
      state <- H.get 
      if isNothing state then 
        H.put $ Just Expanded
      else 
        pure unit 
      