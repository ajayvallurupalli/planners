module Components.Template where

import Prelude

import Halogen as H
import Halogen.HTML as HH
import Type.Proxy (Proxy(..))

_name = Proxy :: Proxy "name"

name :: ∀ index action slots m. Ord index => index -> Input -> (Output -> action) -> H.ComponentHTML action (Slot index slots) m
name i input = HH.slot _name i (component input) input

data Action

type Input = Unit 
type Output = Void

type Slot id slots = (name ::  ∀ query. H.Slot query Output id | slots)

component :: ∀ q m. Input -> H.Component q Input Output m 
component _ = 
  H.mkComponent 
    { initialState: identity
    , render: render
    , eval: H.mkEval $ H.defaultEval 
    }

render :: ∀ s m. s -> H.ComponentHTML Action () m 
render _ = 
  HH.div_
    []