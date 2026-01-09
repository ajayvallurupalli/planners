module Components.General.ButtonMenu
  ( Direction(..)
  , Option
  , Slot
  , _buttonMenu
  , buttonMenu
  , multi
  , solo
  )
  where

import Prelude

import CSS (FlexDirection, column, columnReverse, display, flex, flexDirection, px, row, rowReverse, transform, translate)
import Components.General.FancyButton as FB
import Data.Array (cons, fromFoldable)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Icon (Icon)
import Data.Int (toNumber)
import Data.List (List(..), length, updateAt, (!!), (:))
import Data.Maybe (Maybe(..), fromMaybe')
import Debug (spy)
import Effect.Aff.Class (class MonadAff)
import Extra.CSS (gap)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Type.Proxy (Proxy(..))

data Direction = Up | Right | Left | Down
derive instance Eq Direction

-- clockwise cycle
clockwise :: Direction -> Direction
clockwise Up = Right 
clockwise Right = Down 
clockwise Down = Left 
clockwise Left = Up 

-- to CSS version
fromDirection :: Direction -> FlexDirection
fromDirection Up    = columnReverse
fromDirection Down  = column
fromDirection Right = row
fromDirection Left  = rowReverse

_buttonMenu = Proxy :: Proxy "buttonMenu"

buttonMenu :: ∀ index slots action m. Ord index => MonadAff m => Direction -> Number -> (Option action) -> index -> H.ComponentHTML action (Slot action index slots) m
buttonMenu dir size opt index = HH.slot _buttonMenu index (component dir size) opt identity

data Option action = Solo Icon String action | Multi Icon String Boolean (List (Option action))

--smart constructors so that multi has false as the starting value
solo :: ∀ action. Icon -> String -> action -> Option action
solo photo' label action = Solo photo' label action 

multi :: ∀ action. Icon -> String -> (List (Option action)) -> Option action 
multi photo' label subs = Multi photo' label false subs

data Action action = Raise action | Expand (List Int)

type Slot action index slots = (buttonMenu :: ∀ q. H.Slot q action index | slots)

-- no need to make it more complex than its needed
mapAtIndex :: ∀ action. (Option action) -> (Option action -> Option action) -> List Int -> Maybe (Option action)
mapAtIndex (Solo _ _ _) _ _ = Nothing 
mapAtIndex m fn Nil = pure $ fn m 
mapAtIndex (Multi p s b options) fn (i : Nil) = do --edits the next one
  thingToEdit <- options !! i 
  new <- updateAt i (fn thingToEdit) options
  pure $ Multi p s b new
mapAtIndex (Multi p s b options) fn (i : is) = do 
  next <- options !! i 
  rec <- mapAtIndex next fn is 
  new <- updateAt i rec options 
  pure $ Multi p s b new

toggle :: ∀ action. Option action -> Option action 
toggle (Multi p s b opts) = (Multi p s (not b) opts)
toggle solo' = solo'

component :: ∀ action q i m. MonadAff m => Direction -> Number -> H.Component q (Option action) action m 
component dir size = 
  H.mkComponent 
    { initialState: identity
    , render: render dir Nil
    , eval: H.mkEval $ H.defaultEval 
      { handleAction = handleAction
      }
    }

  where    
    margin = 2.0
    length' = toNumber <<< length
    

    render _ index (Solo  photo label action) = 
      HH.div_
        [FB.fancyButton (Raise action) photo label true size index]
    render dir' index (Multi photo label true sub) = 
      HH.div 
        [ CSS.style do 
            display flex
            flexDirection $ fromDirection dir'
            transform $ translate
              (px $ if dir' == Left then -size * (toNumber $ length sub) - (margin * length' sub) else 0.0)
              (px $ if dir' == Up   then -size * (toNumber $ length sub) - (margin * length' sub) else 0.0)
            gap $ px margin
        ] 
        (cons 
          (FB.fancyButton (Expand index) photo label true size index)
          (fromFoldable 
            $ mapWithIndex (\i a -> render (clockwise dir') (Cons i index) a) sub))
    render _ index (Multi photo label false _) = 
      HH.div_
        [FB.fancyButton (Expand index) photo label true size index]

    handleAction (Raise action) = H.raise action
    handleAction (Expand index) =  
      H.modify_ \s -> 
        fromMaybe' 
          (\_ -> spy "Maybe failed???" s) $ (mapAtIndex s toggle index)