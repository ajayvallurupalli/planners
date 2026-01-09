module Components.General.KeyBind where

import Prelude

import Data.Key (class KeyLayout, KeyFormat(..), alt, control, matchEvent', meta)
import Data.List (foldMap)
import Data.Map (Map, filterKeys, values)
import Data.Maybe (Maybe(..))
import Effect.Class (class MonadEffect, liftEffect)
import Extra (isBodyActive, isMac)
import Halogen as H
import Halogen.HTML as HH
import Halogen.Query.Event (eventListener)
import Type.Proxy (Proxy(..))
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window (document)
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.KeyboardEvent.EventTypes as KET

data Action
  = Initialize 
  | HandleKey KE.KeyboardEvent

withKeyBinds :: ∀ action slots a m. MonadEffect m => KeyLayout a => Ord a => (Map a action) -> H.ComponentHTML action (Slot action slots) m
withKeyBinds binds = HH.slot _withKeyBinds unit (component binds) unit identity


_withKeyBinds = Proxy :: Proxy "withKeyBinds"
--there should only be one per component so the index is unit
type Slot action slots = (withKeyBinds :: ∀ q. H.Slot q action Unit | slots)

specialCommand :: ∀ a. KeyLayout a => a -> Boolean 
specialCommand = control || meta || alt 

component :: ∀ query input action m a
  .  MonadEffect m => KeyLayout a => Ord a
  => Map a action
  -> H.Component query input action m 
component binds = H.mkComponent $
  { initialState: \_ -> Windows --defaults to windows, but checks if mac on init
  , render: \_ -> HH.div_ []
  , eval: H.mkEval $ H.defaultEval 
    { handleAction = handleAction
    , initialize = Just Initialize
    }
  }
  where
    handleAction = case _ of
      Initialize -> do
        document <- H.liftEffect $ document =<< window 
        _ <- H.subscribe $
          eventListener
            KET.keydown
            (HTMLDocument.toEventTarget document)
            (map HandleKey <<< KE.fromEvent)

        whenM (liftEffect isMac) (H.put Mac)

        pure unit

      HandleKey key' -> do
        format <- H.get
        bodyActive <- liftEffect isBodyActive
        let matchKey' x = if bodyActive || specialCommand x then matchEvent' format x key' else false
        foldMap (H.raise) (values $ filterKeys matchKey' binds)
