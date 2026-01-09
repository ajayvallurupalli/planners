module DevM where

--this is the app monad for debugging
--it stays local by using a ref to pretend db

import Prelude

import Capability.Log (class ConsoleLog, Log(..))
import Capability.Solar (class GetSolar, class MonadRequest, class PutSolar, class RequestSolar)
import Control.Monad.Reader (class MonadAsk, ReaderT, ask, runReaderT)
import Control.Monad.Rec.Class (class MonadRec)
import Data.Either (Either(..))
import Data.Map (filter, insert, lookup, member, pop)
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype, unwrap)
import Data.Range (in', intersect)
import Data.Tuple (Tuple(..), snd)
import Data.Tuple.Nested ((/\))
import Data.Typelevel.Undefined (undefined)
import Data.Unity (Galaxy(..), Happening(..), Index, Solar(..), getPreview, inc)
import Effect.Aff (Aff)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Class.Console (log) as Console
import Effect.Now (nowDateTime)
import Effect.Ref (Ref, read, write)
import Halogen as H
import Halogen.Store.Monad (class MonadStore, StoreT, getStore, runStoreT)
import Store (Action, Store, class AppStore, LogLevel(..), reduce)

newtype DevM a = DevM (StoreT Action Store (ReaderT (Ref Galaxy) Aff) a)
derive instance newtypeDevM :: Newtype (DevM a) _

runDevM :: ∀ q i o. Store -> Ref Galaxy -> H.Component q i o DevM → Aff (H.Component q i o Aff)
runDevM initial env component = 
  H.hoist unwrap component #
    runStoreT initial reduce <#> 
      H.hoist (flip runReaderT env)   


derive newtype instance functorDevM :: Functor DevM
derive newtype instance applyDevM :: Apply DevM
derive newtype instance applicativeDevM :: Applicative DevM
derive newtype instance bindDevM :: Bind DevM
derive newtype instance monadDevM :: Monad DevM
derive newtype instance monadEffectDevM :: MonadEffect DevM
derive newtype instance monadAffDevM :: MonadAff DevM
derive newtype instance monadStoreDevM :: MonadStore Action Store DevM
derive newtype instance monadAskDevM :: MonadAsk (Ref Galaxy) DevM
derive newtype instance monadRecDevM :: MonadRec DevM
instance appStoreDevM :: AppStore DevM

instance consoleLogDevM :: ConsoleLog DevM where
  log l = do
    { logLevel } <- getStore
    case logLevel, l of
      Development, Debug str ->  Console.log $ formatDebug str
      Development, Error str -> liftEffect nowDateTime >>= \dt -> Console.log $ formatError dt str
      Production, Error _ -> undefined -- this will error and make me remember, surely
      Production, Debug _ -> pure unit --don't care
    where
      formatDebug str = "[Debug: " <> str <> "]"
      formatError time str = "[Error@" <> show time <> " : " <> str <> "]"
  dumpState _ = getStore >>=
    Console.log <<< show

instance monadRequestDevM :: MonadRequest Index Solar String DevM where
  runRequest i = do 
    (Galaxy g) <- ask >>= (liftEffect <<< read)
    case lookup i g.galaxy of 
      Nothing -> pure $ Left "Could not find it somehow, idk man"
      Just x -> pure $ Right x

instance requestSolarDevM :: RequestSolar String DevM

getRef :: DevM (Tuple (Ref Galaxy) Galaxy)
getRef = do 
  ref <- ask 
  Tuple ref <$> (liftEffect $ read ref)

write' :: ∀ s. s -> Ref s -> DevM Unit 
write' s = liftEffect <<< write s

--  getAllIn :: Range DateTime -> m (Result err SolarMap)
instance getSolarDevM :: GetSolar String DevM where
  getAllIn range = do 
    _ /\ Galaxy g <- getRef 
    pure $ Right $ getPreview <$> filter f g.galaxy
    where
      f (Solar {date}) = 
        case date of 
          At dt -> dt `in'` range
          During rdt -> rdt `intersect` range

instance putSolarDevM :: PutSolar String DevM where
  addSolar s = do 
    ref /\ Galaxy g <- getRef
    write' (Galaxy { next: inc g.next, galaxy: insert g.next s g.galaxy }) ref
    pure $ Right $ Tuple g.next (getPreview s)
  updateSolar i s = do 
    ref /\ Galaxy g <- getRef
    if member i g.galaxy then do
        write' (Galaxy $ g { galaxy = insert i s g.galaxy}) ref
        pure $ Right $ Tuple i (getPreview s)
    else 
      pure $ Left $ show i <> " is not registered"
  deleteSolar i = do 
    ref /\ Galaxy g <- getRef 
    case pop i g.galaxy of 
      Nothing -> pure $ Left ""
      Just ng -> do 
        write' (Galaxy $ g { galaxy = snd ng }) ref
        pure $ Right $ unit
