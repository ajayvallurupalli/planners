module Data.Palette where

import CSS.Color (Color, black, graytone, white)
import Extra.Accessibility (rgba)
import Store (Accessibility)
import Type.Row (type (+))

type Back r = (background :: Color | r)
type Border r = (border :: Color | r)
type Hover r = (hoverBackground :: Color | r)

type ContextMenuPalette = { | Back + Border + Hover + () }
type MainCanvasPalette = { | Back + () }

type GeneralMenuPalete = { | Back + Border + Hover + ()}

type Palette = { contextMenu :: ContextMenuPalette, mainCanvas :: MainCanvasPalette, generalMenu :: GeneralMenuPalete}

colors ∷ Accessibility -> Palette
colors ac = { 
  mainCanvas: { background: white}, 
  contextMenu: {
    background: graytone 0.8,
    hoverBackground: graytone 0.7,
    border: black
  },
  generalMenu: {
    background: rgba ac 255 255 255 0.8,
    hoverBackground: rgba ac 220 220 220 0.8,
    border: black
  }
}