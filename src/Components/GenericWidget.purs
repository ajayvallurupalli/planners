module Components.GenericWidget where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Unity (class Star, GenericStar, Query(..), mkGenericStar, runGenericStar)
import Data.Unity (component) as Star
import Effect.Class (class MonadEffect)
import Halogen as H
import Halogen.HTML as HH
import Type.Proxy (Proxy(..))


genericWidget :: ∀ action index slots m. MonadEffect m => Ord index => index -> GenericStar -> H.ComponentHTML action (Slot index slots) m
genericWidget index = runGenericStar (HH.slot_ _genericWidget index component)

_genericWidget = Proxy :: Proxy "genericWidget"

component :: ∀ state m. MonadEffect m => Star state => H.Component (Query GenericStar) state Void m
component = H.mkComponent
    { initialState: identity 
    , render 
    , eval: H.mkEval $ H.defaultEval { handleQuery = handleQuery }
    }

_inner = Proxy :: Proxy "inner"
type ChildSlot state = (inner :: H.Slot (Query state) Void Unit)

type Slot id slots = (genericWidget :: H.Slot (Query GenericStar) Void id | slots)

render :: ∀ state m. MonadEffect m => Star state => state -> H.ComponentHTML Void (ChildSlot state) m 
render state = HH.slot_ _inner unit (Star.component state) state

-- I think we have to either hardcode every one in or make another data layer for Request vs Tell query 
handleQuery :: ∀ state action a m. Star state => Query GenericStar a -> H.HalogenM state action (ChildSlot state) Void m (Maybe a)
handleQuery (GetContents a) = H.request _inner unit GetContents >>= \s -> pure $ a <$> map mkGenericStar s
handleQuery (Freeze a) = H.tell _inner unit Freeze *> (pure $ Just a)
handleQuery (UnFreeze a) = H.tell _inner unit UnFreeze *> (pure $ Just a)