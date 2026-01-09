module Components.ContextMenu
  ( Action(..)
  , Menu(..)
  , Slot
  , contextMenu
  , Input
  )
  where

import Prelude

import CSS (absolute, backgroundColor, border, byId, hover, maxHeight, position, px, select, solid, star, transform, translate, width)
import CSS.Selector (with)
import Data.Array (cons, mapWithIndex, modifyAt, (!!))
import Data.Bifunctor (bimap)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Palette (colors)
import Data.Range (Point)
import Data.Traversable (sequence)
import Data.Tuple (Tuple, uncurry)
import Data.Tuple.Nested ((/\))
import Data.Typelevel.Undefined (undefined)
import Effect.Class (class MonadEffect)
import Extra (onSnd)
import Extra.Accessibility (class WithAccessibilityM, WithAccessibility, withAccessibility)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Store (class AppStore, Accessibility)
import Type.Proxy (Proxy(..))


data Action o
  = Toggle Int -- I could make only raise have the o and you index the o but its annoying
  | Raise Int
  | Update (WithAccessibility (Input o))

data Menu o
  = Option {enabled :: String, disabled :: String, value :: Boolean, output :: (Boolean -> o)}
  | Selection { text :: String, output :: o }

instance showMenu :: Show (Menu o) where
  show (Option _) = "[Menu Option]"
  show (Selection _) = "Menu Selection"

type Input o = { menu :: Array (Menu o), location :: Point, width :: Number, height :: Number}

type State o = (Tuple Accessibility (Input o))

type Slot id o slots = (contextMenu :: ∀ q. H.Slot q o id | slots)

contextMenu :: ∀ index slots action m
  . Ord index => WithAccessibilityM m
  => index 
  -> (Input action) 
  -> (H.ComponentHTML action (Slot index action slots) m)
contextMenu index input = HH.slot (Proxy :: Proxy "contextMenu") index component input identity

component :: ∀ q o m. WithAccessibilityM m => H.Component q (Input o) o m 
component = withAccessibility $ H.mkComponent 
    { initialState: \{context, input} -> context /\ input
    , render: render
    , eval: H.mkEval $ H.defaultEval 
      { handleAction = handleAction
      , receive = Just <<< Update 
      }
    }

render :: ∀ o m. State o -> H.ComponentHTML (Action o) () m
render (ac /\ state) = HH.div [ CSS.style do 
                        position absolute
                        transform $ uncurry translate $ bimap px px state.location 
                        width $ px state.width
                        backgroundColor (colors ac).contextMenu.background
                        maxHeight $ px state.height
                      ] $ cons 
                        -- this evil code inserts a style tag that selects "menuOptions" 
                        -- because :hover cannot go in a style prop for some reason
                        (CSS.stylesheet $ selector `select` backgroundColor (colors ac).contextMenu.hoverBackground)
                        (mapWithIndex single state.menu) 
  where
    selector = with (with star $ byId "menuOptions") hover
    single i (Option o) = HH.div 
                            [ HE.onClick \_ -> Toggle i, HP.id "menuOptions"
                            , CSS.style $ border solid (px 2.0) (colors ac).contextMenu.border] 
                            [HH.text $ if o.value then o.enabled else o.disabled]
    single i (Selection s) = HH.div 
                            [HE.onClick \_ -> Raise i, HP.id "menuOptions"
                            , CSS.style $ border solid (px 2.0) (colors ac).contextMenu.border] 
                            [HH.text s.text]

handleAction :: ∀ m o. (Action o) -> H.HalogenM (State o) (Action o) () o m Unit
handleAction = case _ of
  Toggle index -> do
    let 
      not' (Option x) = Option $ x { value = not x.value}
      not' other = other
    H.modify_ $ onSnd \s -> s { menu = fromMaybe s.menu $ modifyAt index not' s.menu }

    handleAction $ Raise index

  Raise index -> do
    (_ /\ s) <- H.get
    let 
      out (Option x) = x.output x.value 
      out (Selection x) = x.output
    unit <$ (s.menu !! index <#> out <#> H.raise # sequence)

  Update i -> H.put (i.context /\ i.input)