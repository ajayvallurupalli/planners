module Data.Icon where

import Prelude

import CSS (backgroundColor, height, pct, px, width)
import CSS.Color (Color, black)
import Data.Typelevel.Undefined (undefined)
import Extra.CSS (borderRadius')
import Halogen.HTML as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Halogen.HTML.Properties as HP
import Partial.Unsafe (unsafePartial)

data Icon 
  = Block Color 
  | Photo String
  | Material String

instance showIcon :: Show Icon where
  show (Block c) = "[Icon.Block: " <> show c <> "]"
  show (Photo src) = "[Icon.Photo at src=" <> src <> "]"
  show (Material name) = "[Icon.Material " <> name <> " from Google Material Design]"

blackIcon :: Icon
blackIcon = Block black

icon :: ∀ w i. Number -> Icon -> HH.HTML w i
icon radius (Block color) 
  = HH.div 
    [ CSS.style do 
        backgroundColor color
        width $ px radius
        height $ px radius
        borderRadius' $ pct 50.0
    ] 
    []
icon radius (Photo src) = undefined
icon radius (Material name) = undefined

iconInlay :: ∀ w i. Number -> Icon -> HH.HTML w i 
iconInlay  __  (Block  _ ) = HH.div_ []
iconInlay size (Photo src) = HH.img [HP.src src]
iconInlay size (Material name) = HH.span [HP.class_ $ H.ClassName "material-symbols-outlined"] [HH.text name]

getMaterialName :: Partial => Icon -> String
getMaterialName (Material name) = name

burger :: Icon 
burger = Material "menu"

add :: Icon 
add = Material "add"

debug :: Icon 
debug = Material "bug_report"

canvas :: Icon 
canvas = Material "square"

click :: Icon 
click = Material "left_click"

store :: Icon 
store = Material "database"

rocket :: Icon 
rocket = Material "rocket"

settingsIcon :: Icon 
settingsIcon = Material "settings"

close :: Icon 
close = Material "close"

materials :: Array String 
materials = unsafePartial $ (getMaterialName) <$> 
  [burger, add, debug, canvas, click, store, rocket, settingsIcon, close]