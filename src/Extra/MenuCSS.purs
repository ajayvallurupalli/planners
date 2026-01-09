module Extra.MenuCSS where

import Prelude

import CSS (CSS, alignItems, backgroundColor, border, column, display, flex, flexDirection, height, px, solid, transform, translate, width)
import CSS.Common (center)
import Data.Palette (colors)
import Extra.CSS (merriweather, padding')
import Store (Accessibility)
 
half :: Number -> Number 
half = flip div 2.0

mainMenuCSS :: Accessibility -> Number -> Number -> Number -> Number -> CSS 
mainMenuCSS ac menuWidth menuHeight borderWidth padding = do
  width $ px menuWidth
  height $ px menuHeight
  padding' $ px padding

  backgroundColor (colors ac).generalMenu.background
  border solid (px borderWidth) (colors ac).generalMenu.border

  display flex
  flexDirection column
  alignItems center

  transform $ translate (px $ negate $ half $ padding + menuWidth + borderWidth) (px $ negate $ half $ padding + menuHeight + borderWidth)

  merriweather 300.0