module Extra.CSS where

import Prelude

import CSS (CSS, Color, Size, Value(..), absolute, alignItems, backgroundColor, border, borderRadius, boxShadow, color, column, display, flex, flexDirection, fontFamily, fontStyle, fontWeight, fromString, graytone, height, justifyContent, key, margin, padding, position, px, rgba, row, solid, transform, translate, value, weight, width)
import CSS.Box (bsColor, shadow)
import CSS.Common (center, normal)
import CSS.Font (serif)
import Data.NonEmpty (singleton)

at :: {x :: Number, y :: Number, width :: Number, height :: Number} -> CSS
at a = do
  position $ absolute
  width $ px a.width
  height $ px a.height
  transform $ translate (px a.x) (px a.y)

transparent :: Color
transparent = (rgba 0 0 0 0.0)

borderNone :: CSS 
borderNone = border solid (px 0.0) transparent

borderRadius' :: ∀ s. Size s -> CSS 
borderRadius' x = borderRadius x x x x

padding' :: ∀ a. Size a -> CSS 
padding' x = padding x x x x

margin' :: ∀ a. Size a -> CSS 
margin' x = margin x x x x

editable :: Boolean -> CSS 
editable = (flip when) $ boxShadow $ singleton $ graytone 0.5 `bsColor` shadow (px 0.0) (px 1.0)

centerRowX :: CSS
centerRowX = do 
  display flex
  flexDirection row
  justifyContent center

centerRowY :: CSS
centerRowY = do  
  display flex
  flexDirection row
  alignItems center

centerRowXY :: CSS
centerRowXY = do 
  display flex
  flexDirection row
  justifyContent center
  alignItems center

centerColY :: CSS
centerColY = do 
  display flex
  flexDirection column
  justifyContent center

centerColX :: CSS
centerColX = do 
  display flex
  flexDirection column
  alignItems center

centerColXY :: CSS
centerColXY = do 
  display flex
  flexDirection column
  justifyContent center
  alignItems center

alfa :: CSS 
alfa = do 
  fontFamily ["Alfa Slab One"] (singleton serif)
  fontWeight $ weight 400.0
  fontStyle normal
  color $ graytone 0.25

merriweather :: Number -> CSS 
merriweather weight' = do 
  fontFamily ["Merriweather"] (singleton serif)
  fontWeight $ weight weight'
  fontStyle normal 

gap :: ∀ a. Size a -> CSS 
gap = key $ fromString "gap"

