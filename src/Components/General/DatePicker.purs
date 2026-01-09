module Components.General.DatePicker where

import Prelude

import CSS (Size, alignItems, backgroundColor, black, border, column, cursor, display, flex, flexDirection, height, justifyContent, marginBottom, marginTop, px, row, solid, spaceAround, width)
import Color (rgba) as C
import CSS.Common (center)
import CSS.Cursor (default)
import CSS.Size (calcMult)
import CSS.TextAlign (textAlign)
import CSS.TextAlign as TA
import Data.Array (cons, length, reverse)
import Data.Date (Date, Day, Month(..), Weekday(..), Year, adjust, canonicalDate, day, lastDayOfMonth, month, weekday, year)
import Data.Enum (enumFromTo, fromEnum, pred, succ, toEnum)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromJust, fromMaybe)
import Data.Ord (abs)
import Data.Time.Duration (Days(..))
import Extra (abrWeek, prettyDateFull)
import Extra.CSS (centerColXY, centerRowXY, editable, padding')
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.CSS as CSS
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Partial.Unsafe (unsafePartial)
import Type.Proxy (Proxy(..))

_datePicker = Proxy :: Proxy "datePicker"

datePicker_ :: ∀ a index action slots m. Ord index => Size a -> Boolean -> index -> Input -> H.ComponentHTML action (Slot index slots) m
datePicker_ sz alwaysOpen i input = HH.slot_ _datePicker i (component sz alwaysOpen) input

datePicker :: ∀ a index action slots m. Ord index => Size a -> Boolean -> index -> Input -> (Output -> action) -> H.ComponentHTML action (Slot index slots) m
datePicker sz alwaysOpen i input = HH.slot _datePicker i (component sz alwaysOpen) input

data Action = IncMonth Int | SetDate Date | TogglePicker

data Query a = GetDate (Date -> a) 

type Input = Date 

type State = { open :: Boolean, date :: Date}

data Output = Update Date

type Slot id slots = (datePicker ::  H.Slot Query Output id | slots)

component :: ∀ a m. Size a -> Boolean -> H.Component Query Input Output m 
component sz alwaysOpen = 
  H.mkComponent 
    { initialState: \date -> { open: alwaysOpen, date }
    , render: render sz alwaysOpen
    , eval: H.mkEval $ H.defaultEval 
      { handleAction = handleAction >=> (H.raise <<< Update <<< _.date)
      , handleQuery = handleQuery
      }
    }

weekdays :: Array Weekday
weekdays = enumFromTo Monday Sunday

firstDayOfMonth :: Date -> Date 
firstDayOfMonth dt = canonicalDate (year dt) (month dt) (unsafePartial $ fromJust $ toEnum 1)

incDay :: Int -> Date -> Date 
incDay by = unsafePartial $ fromJust <<< adjust (Days $ toNumber by)

backToMonday :: Date -> Date 
backToMonday dt = if weekday dt == Monday then dt else backToMonday $ incDay (-1) dt

fillWeek :: Date -> (Array Date)
fillWeek = reverse <<< go []
  where 
    go acc dt | weekday dt == Sunday = cons dt acc
    go acc dt | otherwise            = go (cons dt acc) (incDay 1 dt)

fillMonth :: Date -> (Array (Array Date))
fillMonth dt = reverse $ go [] mon
  where
    mon = backToMonday $ firstDayOfMonth dt
    startMonth = month dt 

    go acc dt' 
      | startMonth /= (month dt') 
      && month mon /= (month dt') = acc 
    go acc dt' | otherwise        = go (cons (fillWeek dt') acc) (incDay 7 dt')

--snaps to the last day of the month instead of picking what the day would be
canonicalDate' :: Year -> Month -> Day -> Date
canonicalDate' y m d = let last = (lastDayOfMonth y m) in if d > last then canonicalDate y m last else canonicalDate y m d

adjustByMonth :: Int -> Date -> Maybe Date 
adjustByMonth i = go (abs i)
  where
    diffY = year >>> if i > 0 then succ else pred -- need to make two instances cuz of how the polymorphic 
    diffM = month >>> if i > 0 then succ else pred -- types end up getting forced
    end = if i > 0 then December else January
    start = if i > 0 then January else December

    go 0 dt = pure dt
    go c dt = go (c - 1) =<<
      if month dt == end then canonicalDate' <$> (diffY dt) <@> start <@> day dt
      else canonicalDate' (year dt) <$> (diffM dt) <@> day dt

render :: ∀ a m. Size a -> Boolean -> State -> H.ComponentHTML Action () m 
render sz alwaysOpen state = 
  HH.div
    [ CSS.style do 
        display flex 
        flexDirection column
      ] $ 
    [ HH.p 
        ([ CSS.style $ centerRowXY <> (marginTop $ px 0.0)] <> if alwaysOpen then [] else [HE.onClick \_ -> TogglePicker])
        [HH.p [CSS.style $ editable true] [HH.text shownDate]] -- need seperate tag to make underline only under text
    ]
    <> (if state.open then [picker] else [])

  where
    shownDate = prettyDateFull state.date

    fullMonth = fillMonth state.date

    monthYear dt = (show $ month dt) <> " " <> (show $ fromEnum $ year dt)

    cellWidth = calcMult 2.0 sz

    cellCSS = do 
      width cellWidth
      height sz
      centerColXY

    cell str = HH.div [CSS.style cellCSS] [HH.text $ str]

    dayH dt =
      HH.div
        [ CSS.style do
            cellCSS
            if dt == state.date then backgroundColor (C.rgba 0 0 255 0.3) else pure unit
        , HE.onClick \_ -> SetDate dt
        , HP.class_ $ H.ClassName ""
        ]
        [HH.text $ show $ fromEnum $ day $ dt]

    weekH wk = 
      HH.div 
        [ CSS.style do 
            display flex
            flexDirection row
        ]
        (map dayH wk)

    picker = 
      HH.div 
        [ CSS.style do 
            width $ calcMult 14.0 sz -- 2 char * 7 days per week
            height $ calcMult (toNumber $ 2 + length fullMonth) sz -- + 2 for week row and month row

            marginTop $ px $ -15.0
            marginBottom $ px 15.0
            padding' (px 5.0)

            border solid (px 1.0) black
            display flex
            flexDirection column

            cursor default

        ] $
        [ HH.div 
            [ CSS.style do 

                display flex
                justifyContent spaceAround
                alignItems center

                height $ sz
                width $ calcMult 14.0 sz
            ] 
            [ HH.button [CSS.style $ width cellWidth, HE.onClick \_ -> IncMonth (-12)] [HH.text "<<"]
            , HH.button [CSS.style $ width cellWidth, HE.onClick \_ -> IncMonth (-1)] [HH.text "<"]
            , HH.p 
              [ CSS.style do 
                  width $ calcMult 6.0 sz
                  textAlign TA.center
              ] [HH.text $ monthYear state.date]
            , HH.button [CSS.style $ width cellWidth, HE.onClick \_ -> IncMonth 1] [HH.text ">"]
            , HH.button [CSS.style $ width cellWidth, HE.onClick \_ -> IncMonth 12] [HH.text ">>"]
            ]
        , HH.div
            [ CSS.style do 
                centerRowXY]
            (map (cell <<< abrWeek) weekdays)
        ] <> (map weekH fullMonth)

handleAction :: ∀ m. Action -> H.HalogenM State Action () Output m State
handleAction (IncMonth by) = H.modify \s -> s { date = fromMaybe s.date $ adjustByMonth by s.date}  
handleAction (SetDate dt)  = H.modify \s -> s { date = dt}
handleAction TogglePicker  = H.modify \s -> s { open = not s.open}
  

handleQuery :: ∀ a m. Query a -> H.HalogenM State Action () Output m (Maybe a)
handleQuery (GetDate reply) = H.get <#> \s -> Just $ reply s.date