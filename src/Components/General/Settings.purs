module Components.General.Settings
  where

import Prelude

import CSS (alignItems, backgroundColor, border, borderRadius, column, display, flex, flexDirection, fontSize, height, justifyContent, marginBottom, marginRight, marginTop, pct, px, row, solid, spaceBetween, transform, translate, width)
import CSS.Common (center)
import CSS.Overflow (overflowY, scroll)
import Components.General.FancyButton as FB
import Data.Array (fromFoldable)
import Data.Array as A
import Data.Bifunctor (rmap)
import Data.Foldable (class Foldable)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Icon (blackIcon, close)
import Data.List (List(..), foldMap, foldl, reverse, updateAt, (!!), (:))
import Data.Maybe (Maybe(..), fromMaybe, fromMaybe')
import Data.Palette (colors)
import Data.Set (empty)
import Data.Tuple (fst, snd)
import Data.Tuple.Nested ((/\), type (/\))
import Data.Typelevel.Undefined (undefined)
import Debug (spy, trace)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (class MonadEffect)
import Extra.Accessibility (WithAccessibility, withAccessibility)
import Extra.CSS (alfa, margin', padding', transparent)
import Extra.MenuCSS (mainMenuCSS)
import Halogen (RefLabel(..), getRef, liftEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Store (class AppStore, Accessibility)
import Type.Proxy (Proxy(..))
import Type.Row (type (+))
import Web.HTML.HTMLSelectElement (fromElement, selectedIndex)

type Label = String

type ValidFn a = (Setting a) -> Boolean

newtype Default a = Default a

type SliderData = { top :: Number, bottom :: Number, step :: Number, round :: Boolean}

data Setting a
  = Flag    Label Boolean (Default Boolean) (ValidFn a) (Boolean -> Maybe a) -- label, value, default value, validation function
  | Option  Label (List String) Int (Default Int) (ValidFn a) (Int -> Maybe a) -- label, options, value, default value, validation function
  | Slider  Label SliderData Number (Default Number) (ValidFn a) (Number -> Maybe a) -- label, slider data, value, default value, validatiom function
  | Plain   Label -- label
  | Page    Int (List (Label /\ (Setting a))) -- page creates multiple page options
  | Multi   (List (Setting a)) -- multi places along column

always :: ∀ a. (ValidFn a) 
always = const true 

_settings = Proxy :: Proxy "settings"

settings :: ∀ index action slots m. AppStore m => MonadAff m => Ord index => index -> Input -> (Output -> action) -> H.ComponentHTML action (Slot index slots) m
settings i = HH.slot _settings i component

data Action a
  = Set (List Int) (Setting a) 
  | SetOption (List Int) Label (List String) (Default Int) (ValidFn a) (Int -> Maybe a) -- vals to reconstruct
  | Close
  | Receive (WithAccessibility (Input a))

data Query a r = Get ((Setting a) -> r)

type Input a = (Setting a)

data Output a = CloseO (Setting a)

type Slot id a slots = (settings :: H.Slot (Query a) (Output a) id | slots)

data SettingResult = FlagR Boolean | OptionR Int | SliderR Number 

getSettingResult :: ∀ a. Setting a -> Maybe SettingResult 
getSettingResult (Flag _ val _ _ _)     = pure $ FlagR val 
getSettingResult (Option _ _ val _ _ _) = pure $ OptionR val 
getSettingResult (Slider _ _ val _ _ _) = pure $ SliderR val 
getSettingResult _                    = Nothing

indexAt :: ∀ a. Setting a -> (List Int) -> Maybe (Setting a) 
indexAt (Page _ ss) (i:is) = do   
  (_ /\ at) <- ss !! i 
  indexAt at is
indexAt (Multi ss) (i:is) = do   
  at <- ss !! i 
  indexAt at is
indexAt _ (_:_) = Nothing 
indexAt s Nil = pure s 

type Predicate = SettingResult -> Boolean

getBool :: Predicate 
getBool (FlagR val) = val 
getBool _           = false 

predAt :: ∀ a. Setting a -> Predicate -> (List Int) -> Maybe Boolean 
predAt set pred is = do 
  set' <- indexAt set is 
  pred <$> getSettingResult set'

fromMaybeBool :: Maybe Boolean -> Boolean 
fromMaybeBool Nothing  = false 
fromMaybeBool (Just x) = x

modifyAtIndex :: ∀ a. Setting a -> (Setting a -> Setting a) -> List Int -> Maybe (Setting a)
modifyAtIndex (Page open ss) fn (i:is) = do 
  (lbl /\ at) <- ss !! i 
  rec <- modifyAtIndex at fn is 
  new <- updateAt i (lbl /\ rec) ss 
  pure $ Page open new
modifyAtIndex (Multi ss) fn (i:is) = do 
  at <- ss !! i 
  rec <- modifyAtIndex at fn is 
  new <- updateAt i rec ss 
  pure $ Multi new
modifyAtIndex _ _ (_i:_) = Nothing 
modifyAtIndex s fn Nil   = Just $ fn s

modifyAll :: ∀ a. Setting a -> (Setting a -> Setting a) -> Setting a
modifyAll (Page open ss) fn = Page open $ map (rmap (flip modifyAll fn)) ss
modifyAll (Multi ss) fn = Multi $ map (flip modifyAll fn) ss
modifyAll anyother   fn = fn anyother

restoreDefault :: ∀ a. Setting a -> Setting a
restoreDefault (Flag    lbl _ (Default bol) valid result)     = Flag lbl bol (Default bol) valid result
restoreDefault (Option  lbl ops _ (Default str) valid result) = Option lbl ops str (Default str) valid result
restoreDefault (Slider  lbl sd _ (Default flt) valid result)  = Slider lbl sd flt (Default flt) valid result
restoreDefault (Multi ss)                              = Multi $ map restoreDefault ss
restoreDefault (Page open ss)                          = Page open (map (rmap restoreDefault) ss)
restoreDefault (Plain str)                             = Plain str

isValid :: ∀ a. Setting a -> Setting a -> Boolean 
isValid whole (Flag _ _ _ v _)      = v whole 
isValid whole (Option _ _ _ _ v _)  = v whole 
isValid whole (Slider _ _ _ _ v _)  = v whole 
isValid _ _                       = true

restoreInvalid :: ∀ a. Setting a -> Setting a
restoreInvalid s = modifyAll s (\s' -> if isValid s s' then s' else restoreDefault s')

ints :: List Int -> String 
ints = foldMap show 

type ChildSlot a = FB.Slot (Action a) Unit + ()

component :: ∀ m. AppStore m => MonadAff m => H.Component Query Input Output m 
component = withAccessibility $
  H.mkComponent 
    { initialState: \{context, input} -> context /\ input
    , render: render
    , eval: H.mkEval $ H.defaultEval 
      { handleAction = handleAction
      , handleQuery = handleQuery
      , receive = Just <<< Receive} 
    }
  
  where  
    handleAction (Set index to) = do 
      H.modify_ \(ac /\ s) -> ac /\ (fromMaybe s $ restoreInvalid <$> (modifyAtIndex s (const to) (reverse index)))

    handleAction (SetOption index lbl ops (Default def) valid) = do 
      select <- getRef $ RefLabel $ "select-" <> ints index 
      case select >>= fromElement of 
        Nothing -> pure unit 
        Just el -> do 
          selected <- liftEffect $ selectedIndex el
          handleAction $  Set index $ Option lbl ops selected (Default def) valid

    handleAction Close = do 
      (H.get <#> snd) >>= H.raise <<< CloseO

    handleAction (Receive {context, input}) = H.put $ context /\ input
  
    -- idk why but it needs type
    handleQuery :: ∀ a r m2. Query a r -> H.HalogenM (Accessibility /\ (Input a)) (Action a) (ChildSlot a) Output m2 (Maybe r)
    handleQuery (Get reply) = (H.get <#> snd) >>= pure <<< Just <<< reply

render :: ∀ a m. MonadAff m => (Accessibility /\ (Input a)) -> H.ComponentHTML (Action a) (ChildSlot a) m
render (ac /\ state) = 
  HH.div -- main widget column
    [ CSS.style do 
        mainMenuCSS empty menuWidth menuHeight borderWidth padding 
        overflowY scroll
    ]
    [ HH.div 
        [CSS.style do 
            alfa 
            fontSize $ px 30.0

            display flex 
            flexDirection row
        ]
        [ HH.text "Settings"
        , HH.text "..."
        , HH.div 
            [ CSS.style do 
                transform $ translate (px 120.0) (px $ -29.0)] 
            [FB.fancyButton Close close "" false 25.0 unit]]
    , sub state (Nil) state
    ]
  where
    menuWidth = 400.0
    menuHeight = 400.0
    padding = 20.0
    borderWidth = 3.0

    colors' = colors ac

    cutMargin = HH.div [CSS.style $ (marginBottom $ px $ -10.0) <> (marginTop $ px $ -10.0)] <<< A.singleton
    wrapBorder = 
      HH.div 
        [ CSS.style do
            border solid (px 1.0) colors'.generalMenu.border
            padding' (px 2.0)] 
        <<< A.singleton

    error = Plain "Index Error: Tried to open a non-existent page"

    pageButton open ss super i lbl = 
      HH.div 
        [ CSS.style do 
            border solid (px 1.0) colors'.generalMenu.border
            padding' $ px 2.0
            borderRadius (px 10.0) (px 10.0) (px 0.0) (px 0.0)
            transform $ translate (px if i == 0 then 0.0 else -1.0) (px 1.0)
            backgroundColor $ if i == open then colors'.generalMenu.hoverBackground else transparent
        , HE.onClick \_ -> Set super (Page i ss) --changes open to i
        ]
        [ HH.text lbl]


    sub whole is (Flag lbl val def valid result) = 
      HH.div 
        [ CSS.style do 
            display flex 
            flexDirection row
            justifyContent spaceBetween
            alignItems center
            
            width $ pct 100.0
        ]
        [ HH.p 
            [ CSS.style do  
              fontSize $ px 18.0
              marginRight $ px 5.0
              width $ px 300.0
            ] 
            [HH.text lbl]
        , HH.button 
            [ HE.onClick \_ -> Set is (Flag lbl (not val) def valid result)
            , CSS.style do 
                width $ px 100.0
                height $ px 30.0
            , HP.disabled $ not $ valid whole] 
            [HH.text $ if val then "Disable" else "Enable"]]
      
    sub whole is (Option lbl ops val def valid result) = 
      HH.div 
        [ CSS.style do 
            display flex 
            flexDirection row
            justifyContent spaceBetween
            alignItems center
            
            width $ pct 100.0
        ]
        [ HH.p 
            [ CSS.style do  
              fontSize $ px 18.0
              marginRight $ px 5.0
              width $ px 250.0
            ] [HH.text lbl]
        , HH.select 
            [ HE.onChange \_ -> SetOption is lbl ops def valid result
            , CSS.style do 
                width $ px 150.0
                height $ px 30.0
            , HP.disabled $ not $ valid whole
            , HP.ref $ H.RefLabel $ "select-" <> ints is
            , HP.selectedIndex val
            ] (fromFoldable (map (HH.option_ <<< A.singleton <<< HH.text) ops ))
        ]
       
    sub whole is (Multi ss) = 
      HH.div 
        [ CSS.style do 
            display flex
            flexDirection column

            width $ pct 100.0
        ]
        $ (fromFoldable (mapWithIndex (\i a -> cutMargin $ sub whole (i:is) a) ss))
        <> [HH.button 
              [ CSS.style do 
                  margin' $ px 20.0
              , HE.onClick \_ -> Set is (restoreDefault $ Multi ss)
              ] [HH.text "Restore Default"]]

    sub whole is (Page open ss) = 
      HH.div 
        [ CSS.style do 
            display flex 
            flexDirection column

            marginTop $ px 10.0

            width $ pct 100.0 
        ]
        [ HH.div 
            [ CSS.style do 
                display flex
                flexDirection row

                width $ pct 100.0
            ]
            (fromFoldable (mapWithIndex (\i a -> pageButton open ss is i (fst a)) ss))
        , wrapBorder $ sub whole (open:is) (fromMaybe error $ snd <$> ss !! open)
        ]

    sub _ _ (Plain str) = 
      HH.p 
        [ CSS.style do
            fontSize $ px 18.0
            marginRight $ px 5.0
            width $ px 300.0] 
        [HH.text str]

    sub _ _ _ = undefined
