module Main where

import Prelude

import Components.Home.Main as View
import Data.DateTime (DateTime, adjust)
import Data.History (mkCounted)
import Data.Icon (materials)
import Data.Map as M
import Data.Maybe (fromJust)
import Data.Range (range)
import Data.Set as S
import Data.Time.Duration (Hours(..))
import Data.Tuple.Nested ((/\))
import Data.Unity (Galaxy(..), Index(..))
import DevM (runDevM)
import Effect (Effect)
import Effect.Now (nowDateTime)
import Effect.Ref (new)
import Extra (addMaterialIcons)
import Halogen (liftEffect)
import Halogen.Aff as HA
import Halogen.VDom.Driver (runUI)
import Partial.Unsafe (unsafePartial)
import Store (Store, LogLevel(..))
import Web.HTML (window)
import Web.HTML.Window (innerHeight, innerWidth)

store :: Store 
store = 
  { logLevel: Development
  , solarMap: mkCounted M.empty
  , accessibility: S.empty
  }

nextDay :: DateTime -> DateTime 
nextDay = unsafePartial $ fromJust <<< adjust (Hours 24.0) -- idk how this would fail so unsafe partial is safe?

main :: Effect Unit
main = HA.runHalogenAff do  
  body <- HA.awaitBody

  ref /\ date /\ width /\ height -- genius way to reduce the number of liftEffects.
    <- liftEffect do 
      addMaterialIcons materials
      ref <- new $ Galaxy {next: Index 0, galaxy: M.empty}
      date <- nowDateTime
      window <- window
      width <- innerWidth window
      height <- innerHeight window
      pure $ ref /\ date /\ width /\ height

  rootComponent <- runDevM store ref View.component
  runUI rootComponent {logLevel: Development, view: range date (nextDay date), width: width, height: height} body

-- TODO
{-
  ✅ Main should give window width and height to canvas        √
  ✅ with some subscription so that it updates on resize       √
  
  ✅ Another context menu should be built for choosing which widget to make when clicking new point √
    find a better name than widgets btw
  ✅ that means there also has to be a way to decide which menu should be open √
    and keep the index as unit to ensure only one is open 
  
  ✅ then the widgets for each one has to be built       √ 
    these have to be able to be glued together nicely 
    and the column has to have an option on the side to add, delete, or move the widget
    and so on

  ✅ then the animation engine and the sine lines in the middle √ 
  ✅? making sure everything looks nice √ 

  make the contextMenu cooler, maybe a circular thing that extends out since there aren't too many options

  buttons for specific actions like making a thing if you want to put it to a specific time 
  ✅ and for teleporting between time ranges, since the scrolling is quite slow
    below the date picker for the jump menu, make it that there are jumps to upcoming events

  make the column spawn in a smart place, also depending on how much width there is
  it should look connected to the point its refering to
  
  make the naming actually work so that events can be better interacted with
    events should have names which display by 
    event menu should have a way to rename them

  expand date picker to allow for picking time as well (or maybe a time picker)

  allow for overtime events (Happening.During)
  also allow for continuous events, like for a weekly thing

  fix event gridding, since its pretty broken right now
  allow for gridding to place envents such that they don't intersect
    might have to make an event group when multiple events are in the same area
    since otherwise there would be a ton of ways to overwhelm it

  basic widgets to make: 
    budget tracker
    diary
    tags
    review
    photos
    study tracker
      time trackers in general 
    location? if the api is not too hard 

  some way to look at a grander ovrview, like weeks of months
    can experiment with expanding the view, but otherwise need something else

  all of the above should be enough for a mvp 0.1 release 
  I think this (column spawn on) can reasonably be done in 2 weeks, then ill put this on github
  


  settings
    color customization
  and other screens for interacting with different stuff
    like spreadsheet diary and so on
    might need cross-site state management if the file size gets too big
  connection online to store in some data base
    before doing that, a loocal version wohuld be good to allow for use in the meantime
  accounts
  sharing profile
-}

{- Small things to do
    make menu loading tick bezier clean idk how

    ✅ todo. Make it that showTime automatically turns off after a certain period of time
    might require a subscription, which would also require saving the subscription so that it can be deleted
    and so you're not constantly creating every scroll frame
    ✅ also make it that theres a big text showing what day it is in the bottom right / left
    persona esque

    fix point system for x direction so that it's relative to width
    idk why but right now it really doesn't work with smaller width

    put some random seed to the waves so it doesn't always look the same on reload, maybe based on second

    make a nice expanding transition for ButtonMenu
    ✅ make fancyButton actually support Photo
    ✅ rewrite wrappers/withkeybinds to use output actions like FancyButton and ButtonMenu, 
      instead of querying and supercomponents
        It would have to be a component in the tree of Main, but with no rendered Html and event subscriptions
      just so there is no odd differences between action and query
      and so that you don't need to use UseAction query 
    
  ✅make keyBind read the users os some how. 
    theres no libraries for it so it has to be some wiered navigator.userAgent parsing
    I wish there was an easier solution but idk
    though I think that the only differnetitating needed is windows vs anything else,
    so maybe it can just be "windows" in
    

    Change fancyButton so that instead of this wierd maybe State thing
    its two booleans, one for hover and one for the async timer for hover

    give date picker a way to select month and year without spamming button
      also make close button not look like cancel
      make the code not so ugly around the menus
    
-}

-- Nov 20 -> 2295 lines total
-- Dec 2  -> 2428 lines total
-- Dec 6  -> 2804 lines total
-- Dec 22 -> 3221 lines total
-- Dec 27 -> 3806 lines total