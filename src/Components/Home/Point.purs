module Components.Home.Point
  ( Output(..)
  , Slot
  , point 
  , Action
  )
  where

import Prelude

import CSS (absolute, height, pct, position, px, transform, translate, width)
import CSS.TextAlign (center, textAlign)
import Data.Maybe (Maybe(..))
import Data.Icon (Icon, icon)
import Data.Range (Point)
import Data.Tuple (Tuple(..))
import Extra (onContextMenu)
import Extra.CSS (borderRadius')
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Type.Proxy (Proxy(..))
import Web.Event.Internal.Types (Event)

-- this needs to be a newtype because of the recursive part
-- this ugly thing is just so that anything that would use an action
-- can just call a halogen effect directly
-- which is overly powerful but saves boilerplate for easy stuff
newtype Action m = Action (H.HalogenM InputAndState (Action m) () Output m Unit)

data Output = LeftClicked | RightClicked Event 

type Slot id slots = (point :: ∀ q. H.Slot q Output id | slots)

point :: ∀ index slots action m. Ord index => (Output -> action) -> index -> Point -> Boolean -> String -> Icon -> (H.ComponentHTML action (Slot index slots) m)
point handler index location showTime dateStr icon = HH.slot (Proxy :: Proxy "point") index (component icon) {location, showTime, dateStr} handler

type InputAndState = {location :: Point, showTime :: Boolean, dateStr :: String} 

component :: ∀ q m. Icon -> H.Component q InputAndState Output m 
component icon = 
  H.mkComponent 
    { initialState: identity
    , render: render icon
    , eval: H.mkEval $ H.defaultEval 
      { handleAction = \(Action x) -> x 
      , receive = Just <<< Action <<< H.put 
      }
    }

render :: ∀ m. Icon -> InputAndState -> H.ComponentHTML (Action m) () m 
render p {location: Tuple x y, showTime, dateStr} = 
  HH.div 
    [ CSS.style do 
        position absolute
        transform $ translate (px x) (px y)
    , HE.onClick \_ -> Action $ H.raise LeftClicked
    , onContextMenu \e -> Action $ H.raise $ RightClicked e
    ] $
    [ icon 10.0 p ] <> if not showTime then [] else [label]
  where
    label = HH.div 
        [ CSS.style do 
            transform $ translate (px $ -45.0) (px $ 4.0) -- puts it a little below and centers it. idk how to not hardcode it
            width $ px 100.0
            height $ px 10.0
            borderRadius' $ pct 50.0
            textAlign center
        , HP.class_ $ H.ClassName "non-selectable"
        ] [HH.text dateStr]
