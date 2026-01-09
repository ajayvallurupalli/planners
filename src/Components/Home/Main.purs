module Components.Home.Main where

import Prelude

import CSS (absolute, display, easeInOut, flex, flexGrow, fontSize, height, marginLeft, marginRight, opacity, pct, position, px, sec, transform, transition, translate, width)
import CSS.TextAlign (leftTextAlign, rightTextAlign, textAlign)
import CSS.Transform (translateY)
import Capability.Log (class ConsoleLog, dumpState, hush, logDebug, logError)
import Capability.Solar (class PutSolar, runRequest)
import Components.ContextMenu (Menu(..))
import Components.ContextMenu as CM
import Components.General.ButtonMenu as BM
import Components.General.KeyBind as KB
import Components.General.Settings as SE
import Components.Home.Animation as Animation
import Components.Home.Canvas.Animate as Canvas
import Components.Home.Column as Column
import Components.Home.JumpMenu as JM
import Components.Home.Point as Point
import Components.Widgets.Widgets (allWidgets)
import Control.Monad.Reader (lift)
import Control.Monad.Rec.Class (class MonadRec)
import Control.Plus (class Plus)
import Control.Plus (empty) as P
import Data.Array (cons, filter, fromFoldable)
import Data.Array as A
import Data.Bitraversable (bisequence)
import Data.Date (diff) as Date
import Data.DateTime (DateTime(..), adjust, date, diff)
import Data.Either (Either(..))
import Data.Foldable (class Foldable, find, foldr)
import Data.Generic.Rep (class Generic)
import Data.Hide (Hide(..))
import Data.History (Counted, unCounted)
import Data.Icon (blackIcon, rocket, settingsIcon)
import Data.Icon as I
import Data.Int (round, toNumber)
import Data.Key (MacFormat(..), emptyMacKeyPattern, redoKey, undoKey)
import Data.List (List(..)) as L
import Data.List (List(..), (:))
import Data.Map (Map, empty, insert, keys, lookup, toUnfoldable)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Newtype (unwrap)
import Data.Number (abs, ln2, log, sign, sqrt)
import Data.Range (High(..), Low(..), Point, Range(..), expand, getBottom, in', move, notin, range, within)
import Data.Set (member)
import Data.Set as S
import Data.Show.Generic (genericShow)
import Data.Time.Duration (class Duration, Hours(..), Milliseconds(..), Minutes(..), fromDuration)
import Data.Tuple (Tuple(..), fst, snd, uncurry)
import Data.Tuple.Nested ((/\), type (/\))
import Data.Typelevel.Undefined (undefined)
import Data.Unity (GenericStar, Happening(..), Index, Solar, mkSolar)
import Effect (Effect)
import Effect.Aff.Class (class MonadAff)
import Effect.Random (randomRange)
import Effect.Ref (Ref, new)
import Extra (bimap', mkTimer, onContextMenu, onSnd, prettyDate', prettyDateFull', prettyDateTime, (<##>), (<@@>))
import Extra.Accessibility (class WithAccessibilityM)
import Extra.CSS (alfa, centerRowY, merriweather)
import Halogen (liftEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Query.Event (eventListener)
import Halogen.Store.Connect (Connected, connect)
import Halogen.Store.Monad (updateStore)
import Halogen.Store.Select (Selector, selectEq)
import Store (Action(..)) as Store
import Store (class AppStore, Accessibility, AccessibilityOptions(..), LogLevel(..), SolarMap, Store, addSolar', deleteSolar', updateSolar')
import Type.Proxy (Proxy(..))
import Type.Row (type (+))
import Web.Event.Event (EventType(..))
import Web.Event.Event as Event
import Web.Event.Internal.Types (Event)
import Web.HTML (window)
import Web.HTML.Window as Window
import Web.UIEvent.MouseEvent as ME
import Web.UIEvent.WheelEvent as WE

scrollVelocityMultiplier :: Number 
scrollVelocityMultiplier = 0.2

scrollFunction :: Number -> Number 
scrollFunction x = sign x * 1.0 * sqrt (abs x)

scrollDecay :: Number
scrollDecay = 0.95

minScrollVelocity :: Number 
minScrollVelocity = 0.0

--from a pretty simple geometric series
scrollInverseRatio :: Number
scrollInverseRatio = (1.0 / (1.0 - scrollFunction scrollDecay)) 

scrollInverse :: Number -> Number
scrollInverse x = sign x * 5.0 * (x * x) / (scrollInverseRatio * scrollInverseRatio)


type Input = 
  { logLevel :: LogLevel
  , view :: Range DateTime
  , width :: Int
  , height :: Int
  }

type Settings = {
  accessibility :: Accessibility
}

emptySettings :: Settings
emptySettings = { accessibility: S.empty}

type State = 
  { solarMap :: SolarMap
  , clickLocation :: Maybe Point
  , logLevel :: LogLevel
  , menu :: ContextSubMenu
  , openSolar :: Maybe (Index /\ Solar) -- todo: unify openSolar and openMenu. it looks annoying but its better code
  , openMenu :: Maybe MenuType
  , width :: Int
  , height :: Int
  , view :: Range DateTime
  , mouseLocation :: Point
  , showCursorTime :: Boolean
  , showTime :: Boolean
  , showTimeScroll :: Boolean --only on while scrolling, so it doesn't interfere with usersettings
  , scrollVelocity :: Number
  , animationRef :: Maybe (Hide (Ref (Array Number))) --specifically managed by the animation. It's bad code but It looks nice
  , settings :: Settings
  }

type Context = {
  solarMap :: Counted SolarMap,
  settings :: Settings
}

deriveState :: Connected Context Input -> State 
deriveState { context: {solarMap, settings: s'}, input: {logLevel, view} } =
    { solarMap: unCounted solarMap, clickLocation: Nothing
    , logLevel, menu: Main, openSolar: Nothing, width: 0
    , height: 0, view, mouseLocation: Tuple (-100.0) (-100.0), showCursorTime: false
    , showTime: false, scrollVelocity: 0.0, showTimeScroll: false, animationRef: Nothing, openMenu: Just Settings, settings: s' }

select :: Selector Store Context 
select = selectEq \store -> {solarMap: store.solarMap, settings: {accessibility: store.accessibility}}

data ContextSubMenu = Main | Widget

derive instance Generic ContextSubMenu _ 
instance Show ContextSubMenu where 
  show = genericShow

data MenuType = Jump | Settings
derive instance Generic MenuType _ 
derive instance Eq MenuType
instance Show MenuType where 
  show = genericShow

data ToggleOption = ShowCursorTime | ShowTime | CloseContextMenu | Menu MenuType

data DebugAction = DumpStore | DumpCanvas | DumpDate

data Action 
  = Initialize
  | Receive (Connected Context Input)
  | SetWindowBounds Window.Window
  | IconClicked Index 
  | RightClick Event  --  it needs the event because rightclick is dumb
  | NewPoint -- output for baseMenu
  | UpdateSolar Index Solar
  | DeleteSolar Index
  | Debug DebugAction -- output for debugMenu, only enabled in development production level
  | NewStar GenericStar -- should be empty at start
  | UpdateMouse Int Int
  | Scroll Number -- actual event from mouse
  | ScrollTick-- processing for coolness
  | Toggle ToggleOption
  | CloseSettings Boolean

_canvas = Proxy :: Proxy "canvas"

type CanvasSlot slots = (canvas :: ∀ o q. H.Slot q o Unit | slots)

type Slots = CM.Slot Unit Action + Point.Slot Index + Column.Slot Unit 
           + CanvasSlot + BM.Slot Action Int + KB.Slot Action 
           + JM.Slot Unit + SE.Slot Unit + ()

baseMenu :: Array (CM.Menu Action)
baseMenu = [ ]

newPoint :: Array (CM.Menu Action)
newPoint = [ Selection {text: "Create a new point", output: NewPoint} ]

pointSettingsMenu :: Index -> Array (CM.Menu Action)
pointSettingsMenu icon = [ Selection { text: "Delete Point", output: DeleteSolar icon}] 

debugMenu :: Array (CM.Menu Action)
debugMenu = [ Selection {text: "Debug > Dump Store", output: Debug DumpStore}
            , Selection {text: "Debug > Dump Canvas State", output: Debug DumpCanvas}
            , Selection {text: "Debug > Dump Clicked Date", output: Debug DumpDate}]

widgetMenu :: Array (CM.Menu Action) 
widgetMenu = map item allWidgets
  where 
    item x = Selection { text: "Create New " <> x.name, output: NewStar $ x.state}

keyBinds :: Map MacFormat Action
keyBinds = foldr (uncurry insert) empty 
  [ undoKey /\ undefined
  , redoKey /\ undefined
  , hKey /\ Toggle ShowCursorTime
  , gKey /\ Toggle ShowTime
  , wKey /\ (Scroll 50.0)
  , sKey /\ (Scroll $ -50.0)]
  where 
    hKey = MacFormat $ emptyMacKeyPattern { key = "h" }
    gKey = MacFormat $ emptyMacKeyPattern { key = "g" }
    sKey = MacFormat $ emptyMacKeyPattern { key = "s" }
    wKey = MacFormat $ emptyMacKeyPattern { key = "w" }

options :: BM.Option Action
options = 
  BM.multi I.burger "Options" $
    (BM.multi I.debug "Debug Options"   
      $ BM.solo I.canvas "Canvas" (Debug DumpCanvas)
      : BM.solo I.store "Store"  (Debug DumpStore)
      : BM.solo I.click "Mouse"  (Debug DumpDate)
      : L.Nil)
    : BM.solo rocket "Jump" (Toggle $ Menu Jump)
    : BM.solo settingsIcon "Settings" (Toggle $ Menu Settings)
    : L.Nil    

settings :: Settings -> SE.Setting
settings {accessibility} = 
  SE.Page 0 
    $ ("Accessibility" /\ (SE.Multi 
                          $ (SE.Flag "Reduced Movement" (ReducedMovement `member` accessibility) (SE.Default false) SE.always)
                          : (SE.Flag "Reduced Transparency" (ReducedTransparency `member` accessibility) (SE.Default false) SE.always)
                          : Nil))
    : Nil

onAccessibility :: (Accessibility -> Accessibility) -> (Settings -> Settings) 
onAccessibility fn = \s -> s { accessibility = fn s.accessibility}

unsettings :: SE.Setting -> Settings 
unsettings se = SE.deconstruct se emptySettings 
  [ SE.getBool /\ (0:0:Nil) /\ (onAccessibility $ S.insert ReducedMovement) /\ (onAccessibility $ S.delete ReducedMovement)
  , SE.getBool /\ (0:1:Nil) /\ (onAccessibility $ S.insert ReducedTransparency) /\ (onAccessibility $ S.delete ReducedTransparency)]

component :: ∀ q e o m. MonadRec m => MonadAff m => ConsoleLog m => PutSolar e m => AppStore m => H.Component q Input o m 
component = connect select $
  H.mkComponent
    { initialState: deriveState 
    , render 
    , eval: H.mkEval $ H.defaultEval 
      { handleAction = handleAction
      , receive = Just <<< Receive
      , initialize = Just Initialize
      }
    }

tooClose :: Point -> Point -> Boolean 
tooClose = within 40.0

logTimingFunc :: Number -> Number -> Number
logTimingFunc y h = (1.0/3.0) * (log $ abs $ (h - y - 100.0) / h) + 1.0

mkMenu :: State -> Array (Menu Action)
mkMenu state = mainMenu <> debug
  where
  mainMenu = case state.menu of
    Main -> baseMenu <> newPoint'
    Widget -> widgetMenu
  debug = case state.logLevel of
    Development -> debugMenu
    Production -> []
  newPoint' = fromMaybe [] $ state.clickLocation <#> \loc -> 
    case find (tooClose loc <<< snd) $ ((onSnd $ \sol -> gridEvent state.height state.width sol.pos state.view sol.date) <$> toUnfoldable state.solarMap :: Array _) of --needs casting for find Foldable Unfoldable you get it
      Just (Tuple x _) -> pointSettingsMenu x
      Nothing -> newPoint

centerMenu :: ∀ m
  .  WithAccessibilityM m => MonadAff m => ConsoleLog m 
  => State -> Maybe MenuType -> HH.ComponentHTML Action Slots m
centerMenu _     Nothing  = HH.div_ [] 
centerMenu state (Just x) = case x of 
  Jump -> 
    let 
      msToMin = flip div $ 1000.0 * 60.0
      jumpMenuHandler (JM.JumpTo dt) = 
        Scroll $ scrollInverse $ msToMin $ unwrap $ fromDuration $ (Date.diff dt (date $ getBottom $ state.view) :: Milliseconds)
    in
      HH.div 
        [ HP.class_ $ H.ClassName "jumpMenu"
        , CSS.style do 
            position absolute
            transform $ translate (px $ toNumber $ state.width / 2) (px $ toNumber $ state.height / 2)    
        ]
        [JM.jumpMenu unit jumpMenuHandler]
  Settings -> 
    HH.div 
      [ HP.class_ $ H.ClassName "settings"
      , CSS.style do 
          position absolute
          transform $ translate (px $ toNumber $ state.width / 2) (px $ toNumber $ state.height / 2)
      ]
      [SE.settings unit (settings state.settings) (\(SE.CloseO _) -> CloseSettings true)]
    


--aff and rec for the canvas
render :: ∀ m. MonadRec m => MonadAff m => AppStore m => ConsoleLog m => State -> H.ComponentHTML Action Slots m
render state =
  let 
    mkContextMenuState loc = loc <#> \l -> { menu: mkMenu state, location: l, width: 200.0, height: 1000.0}
    pointHandler i =
      (case _ of
        Point.LeftClicked -> IconClicked i 
        Point.RightClicked e -> RightClick e)  
    point' i = lookup i state.solarMap <#> \sol -> 
      Point.point (pointHandler i) i (gridEvent state.height state.width sol.pos state.view sol.date) (state.showTime || state.showTimeScroll) 
        (prettyDateTime sol.date) sol.photo 
    columnHandler i = 
      case _ of
        Column.CloseO n -> UpdateSolar i n
    mkContextMenu menu = [CM.contextMenu unit menu]
    columnInput starMenu = {x: 100.0, y: 100.0, width: 400.0, height: 400.0, sol: starMenu}
    showCursorTime x y = (unGridEvent state.height state.view $ Tuple x y) <#> \date ->
      [HH.div [CSS.style do 
                transform $ translate (px x) (px y)
                position absolute] 
              [HH.text $ prettyDateTime $ date]]
    smallDate dt =  
      let (Tuple _ y) = gridEvent state.height state.width 0.0 state.view (At dt) in
      HH.div 
        [CSS.style do 
          position absolute
          transform $ translate (px $ 15.0) (px y)
          width $ pct 100.0
          merriweather 600.0
          textAlign leftTextAlign

          centerRowY
        ]
        [ HH.p_ [HH.text ">"]
        , HH.u [CSS.style $ opacity $ logTimingFunc y (toNumber state.height) ] [HH.text $ prettyDate' dt]] -- r
    bigdate dtText = HH.div 
      [ HP.class_ (H.ClassName "bigdate not-selectable") 
      , CSS.style do 
          display flex
          transform $ translateY (px $ toNumber state.height - 85.0) -- y 
          position absolute 
          width $ pct 96.0
          marginRight $ pct 2.0
          marginLeft $ pct 2.0
          fontSize $ px 50.0
          alfa
        ]
      [ HH.div [CSS.style do flexGrow 1.0] [] -- these weird flex-grow tags are a way to transition alignment
      , HH.u_
          [HH.text $ dtText]
      , HH.div [CSS.style do 
                  flexGrow $ if state.width > 1000 then 0.0 else 1.0 
                  transition "flex-grow" (sec 0.8) easeInOut (sec 0.0)
      ] []
      ]
    attatchKeyBinds = KB.withKeyBinds keyBinds

    optionMenu = HH.div 
      [ HP.class_ $ H.ClassName "optionsMenu"
      , CSS.style do 
          position absolute
          transform $ translate (px 50.0) (px $ toNumber state.height - 100.0)
      ] 
      [BM.buttonMenu BM.Up 50.0 options 1]
  in
  HH.div  ([ HE.onMouseMove \i -> UpdateMouse (ME.clientX i) (ME.clientY i)] 
          <> if isNothing state.openSolar then [HE.onWheel $ Scroll <<< WE.deltaY] else []) $ -- no scrolling when menu is open. idk if i can write this w/o paren
    [ HH.div [HP.class_ (H.ClassName "keybinder")] [attatchKeyBinds]
    , HH.div [HP.class_ (H.ClassName "stars")]  -- alot of these classNames are just so the html is easier to read
      (fromMaybe (HH.div_ []) <$> point' <$> (fromFoldable $ keys state.solarMap))
    , HH.div [HP.class_ (H.ClassName "contextmenu")] $
        fromMaybe [] $ mkContextMenu <$> mkContextMenuState state.clickLocation
    , HH.div [HP.class_ (H.ClassName "column")] $
        fromMaybe [] $ A.singleton <$> (Column.column unit <<< columnInput <$> (map snd state.openSolar) <*> (columnHandler <$> map fst state.openSolar)) 
    , HH.div [HP.class_ (H.ClassName "showcursortime not-selectable")] $ 
        if state.showCursorTime then fromMaybe [] $ uncurry showCursorTime $ state.mouseLocation else []
    , bigdate $ prettyDateFull' $ getBottom state.view
    , HH.div 
      [ HP.class_ (H.ClassName "smalldates not-selectable")
      ] $ (map smallDate $ filter (flip in' state.view) $ getDayStarts state.view)
    , optionMenu
    , centerMenu state state.openMenu
    , HH.div 
      [CSS.style do 
          width $ pct 100.0
          height $ pct 100.0
      , onContextMenu \e -> RightClick e
      , HP.class_ $ H.ClassName "canvas"
      ]
      [ HH.slot_ _canvas unit Canvas.component { dimensions: {width: state.width, height: state.height}
                                               , animation: Animation.animation state.scrollVelocity (fromMaybe undefined (map unwrap state.animationRef)) }]
    ]


getDayStarts :: Range DateTime -> Array DateTime
getDayStarts (Range (Low start) (High end)) = go (Just start) []
  where 
    startOfDay (DateTime dt _) = (DateTime dt bottom)
    nextDay =  adjust (Hours 24.0) -- i don't really feel like doing this all in maybe as well, and I don't know how this could even fail
    go date acc = case date of 
      Just date' | end > startOfDay date' -> go (nextDay date') (cons (startOfDay date') acc)
      _ -> acc

--extra stuff for the x direction
gridEvent :: Int -> Int -> Number -> Range DateTime -> Happening -> Point
gridEvent height width pos (Range (Low start) (High end)) (At datetime) = 
  let 
    end' = unwrap ((diff end start) :: Milliseconds)
    datetime' = unwrap ((diff datetime start) :: Milliseconds)
    y = (datetime' / end') * (toNumber height)
  in Tuple (toNumber width * pos) y
gridEvent _ _ _ _ _ = undefined

unGridEvent :: Int -> Range DateTime -> Point -> Maybe Happening
unGridEvent height (Range (Low start) (High end)) (Tuple _ y) = 
  let 
    end' = unwrap ((diff end start) :: Milliseconds)
    y' = y / (toNumber height) 
    diff' = (Milliseconds $ y' * end')
    in At <$> adjust diff' start

--cinema
--this doesn't change order right?
remove :: ∀ f a. Eq a => Foldable f => Plus f => (a -> f a -> f a) -> a -> f a -> f a  
remove cons elem = foldr go P.empty 
  where
    go x lst = if elem == x then lst else cons x lst

protectedArea :: Int -> Range Int 
protectedArea width = range (2 * width / 5) (width * 3 / 5)

toPosition :: Int -> Number -> Effect Number
toPosition width click = if round click `in'` (expand 20 $ protectedArea width) then leftOrRight click else randomLeftOrRight
  where
    width' = toNumber width 
    leftOrRight x = pure $ x / width'
    randomLeftOrRight = do 
      rnum <- randomRange (-20.0) (20.0)
      pure $ if click < width' / 2.0 then (rnum + toNumber (2 * width / 5)) / width' else (rnum + toNumber (3 * width / 5)) / width'

adjust' :: forall d. Duration d => d -> DateTime -> DateTime
adjust' x y = fromMaybe y (adjust x y)

closeMenus :: ∀ o m e. ConsoleLog m => AppStore m => MonadAff m => PutSolar e m => Maybe MenuType -> H.HalogenM State Action Slots o m Unit
closeMenus (Just Settings) = handleAction $ CloseSettings false
closeMenus _ = pure unit 

--Action order for making a new point: 
--RightClick -> Sets ClickLocation -> Allows Menu to be rendered -> Menu Option runs NewPoint -> NewPoint changes MenuType to Widget -> Widget Option runs NewStar
handleAction :: ∀ o m e
  . ConsoleLog m => AppStore m => MonadAff m => PutSolar e m
  => Action -> H.HalogenM State Action Slots o m Unit
handleAction = case _ of
  Initialize -> do
    window <- liftEffect window
    handleAction $ SetWindowBounds window
    _ <- H.subscribe $ 
      eventListener
        (EventType "resize")
        (Window.toEventTarget window)
        (Event.target >=> Window.fromEventTarget >>> (map SetWindowBounds))

    animationRef' <- liftEffect $ new []
    H.modify_ \s -> s { animationRef = Just $ Hide animationRef' }

    _ <- H.subscribe (mkTimer 10.0 ScrollTick)
        

    pure unit

  Receive {context: {solarMap, settings: s'}, input: _} -> do 
    logDebug $ "Got new input! " <> show solarMap 
    H.modify_ \s -> s { solarMap = unCounted solarMap, settings = s' }

  SetWindowBounds window -> do --cinema
    width /\ height <- bisequence $ Window.innerWidth /\ Window.innerHeight <@@> window <##> liftEffect
    H.modify_ \s -> s { width = width, height = height }


  IconClicked i -> do
    logDebug $ show i <> " was clicked"
    solarOrErr <- lift $ runRequest i
    case solarOrErr of 
      Left err -> logError $ show err
      Right solar -> H.modify_ \s -> s { openSolar = Just $ i /\ solar }
    --H.modify_ \s -> s { openSolar = (flip alt) (Just i) $ s.openSolar >>= \pre -> if i == pre then Nothing else Just i }

  RightClick e -> 
    case ME.fromEvent e of 
      Just me -> do
        logDebug ("Right Click at (" <> show (ME.clientX me) <> "," <> show (ME.clientY me) <> ")")
        { width } <- H.get
        if ME.clientX me `notin` (protectedArea width) then
          H.modify_ \s -> s {clickLocation = Just $ ME.clientX me /\ ME.clientY me <##> toNumber, menu = Main}
        else (handleAction $ Toggle CloseContextMenu)     
      Nothing -> logDebug "Right Click fail???"

  NewPoint -> do
    state <- H.get 
    case state.clickLocation of 
      Nothing -> logDebug "Menu fail???"
      Just point -> do
        logDebug $ "Making point at " <> show point
        H.modify_ \s -> s { menu = Widget }

  NewStar gs -> do 
    logDebug "New Star!"
    { clickLocation, height, view, width } <- H.get
    case join $ unGridEvent height view <$> clickLocation, clickLocation of -- maybe from clickLocation and maybe from unGridEvent, join to one maybe
      Just h, Just (Tuple x _) -> do
        position <- liftEffect $ toPosition width x
        hush $ addSolar' (mkSolar "Test Name" h blackIcon position gs ) 
      _, _ -> logError $ "I'm really not sure how this bug could happen, heres some ideas: " <> show {loc: clickLocation, case_: unGridEvent height view <$> clickLocation, height: height, view: view}
    handleAction $ Toggle CloseContextMenu

  UpdateSolar index new -> do
    logDebug $ "Updating index: " <> show index <> " to " <> show new
    _ <- updateSolar' index new
    handleAction $ Toggle CloseContextMenu

  DeleteSolar index -> do
    logDebug $ "Deleting index: " <> show index
    _ <- deleteSolar' index
    handleAction $ Toggle CloseContextMenu

  Debug DumpStore -> dumpState unit 
  Debug DumpCanvas -> (show >>> logDebug) =<< H.get -- w reverse bind
  Debug DumpDate -> do 
    state <- H.get 
    case state.clickLocation of
      Nothing -> logError "You need to click first!"
      Just loc -> logDebug $ show $ {point: loc, date: unGridEvent state.height state.view loc}

  UpdateMouse x y -> H.modify_ \s -> s { mouseLocation = bimap' toNumber $ Tuple x y}

  Scroll y -> 
    H.modify_ \s -> 
      if isNothing s.openSolar && isNothing s.openMenu
      then s { scrollVelocity = s.scrollVelocity + y * scrollVelocityMultiplier, showTimeScroll = true  }
      else s

  ScrollTick -> do 
    { scrollVelocity } <- H.get

    if scrollVelocity == 0.0 then pure unit else do --hopefully this helps with performance a little
      let direction = Minutes $ scrollFunction scrollVelocity
      
      if (abs scrollVelocity) < minScrollVelocity then 
        H.modify_ \s -> s { view = move adjust' direction s.view, scrollVelocity = 0.0, showTimeScroll = false }
      else do 
        H.modify_ \s -> s { view = move adjust' direction s.view, scrollVelocity = (scrollDecay * scrollVelocity)}

  Toggle ShowCursorTime   -> H.modify_ \s -> s { showCursorTime = not s.showCursorTime}
  Toggle ShowTime         -> H.modify_ \s -> s { showTime       = not s.showTime}
  Toggle CloseContextMenu -> H.modify_ \s -> s { clickLocation = Nothing, openSolar = Nothing }
  Toggle (Menu m)         -> do 
    { openMenu } <- H.get
    closeMenus openMenu *> (H.modify_ \s -> if s.openMenu == Just m then s { openMenu = Nothing } else s { openMenu = Just m})

  CloseSettings close -> do 
    se <- H.request SE._settings unit SE.Get
    case se of   
      Nothing -> pure unit 
      Just se' -> do 
        let new = unsettings se'
        updateStore $ Store.NewSettings new.accessibility
        H.modify_ \s -> if close then s { openMenu = Nothing } else s