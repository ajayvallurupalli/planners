module Capability.Log where

import Prelude

import Data.DateTime (DateTime)
import Data.Either (Either, either)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Now as Now
import Halogen (HalogenM, lift)

data Log 
  = Error String 
  | Debug String

class Monad m <= ConsoleLog m where
  log :: Log -> m Unit
  dumpState :: Unit -> m Unit

instance consoleLogHalogenM :: ConsoleLog m => ConsoleLog (HalogenM st act slots msg m) where
  log = lift <<< log 
  dumpState = lift <<< dumpState

logError :: ∀ m. ConsoleLog m => String -> m Unit
logError = log <<< Error

logDebug :: ∀ m. ConsoleLog m => String -> m Unit
logDebug = log <<< Debug

hush :: ∀ m e. ConsoleLog m => Show e => m (Either e Unit) -> m Unit 
hush x = x >>= either (show >>> logError) pure