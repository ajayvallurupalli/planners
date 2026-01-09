module Capability.Solar where

import Prelude

import Data.DateTime (DateTime)
import Data.Either (Either)
import Data.Map (Map)
import Data.Range (Range)
import Data.Tuple (Tuple)
import Data.Unity (Index, Solar, Preview)
import Halogen (HalogenM, lift)


type Result e a = Either e a
type SolarMap = Map Index Preview -- this is from Store.purs, copying it to avoid cyclical depend

--todo: put this in another file, since its a much more generic interface
class (Monad m, Show err) <= MonadRequest req out err m | req -> out, m -> err where
  runRequest :: req -> m (Result err out)

instance monadRequestHalogenM :: MonadRequest req out err m => MonadRequest req out err (HalogenM st act slots msg m) where
  runRequest = lift <<< runRequest 

class (MonadRequest Index Solar err m) <= RequestSolar err m

instance requestSolarHalogenM :: RequestSolar err m => RequestSolar err (HalogenM st act slots msg m)

-- idk if i need to restate the functional dependency every time
class (RequestSolar err m) <= GetSolar err m | m -> err where
 -- gives you a map with the key as the date and icon, and the value as a Request which returns the Solar Needed
 -- This allows us to only make the request for a specific thing when its specifically needed
  getAllIn :: Range DateTime -> m (Result err SolarMap)

instance getSolarHalogenM :: GetSolar err m => GetSolar err (HalogenM st act slots msg m) where
  getAllIn = lift <<< getAllIn

class (RequestSolar err m) <= PutSolar err m | m -> err where
  addSolar :: Solar -> m (Result err (Tuple Index Preview))
  updateSolar :: Index -> Solar -> m (Result err (Tuple Index Preview))
  deleteSolar :: Index -> m (Result err Unit)

instance putSolarHalogenM :: PutSolar err m => PutSolar err (HalogenM st act slots msg m) where
  addSolar = lift <<< addSolar
  updateSolar i = lift <<< updateSolar i 
  deleteSolar = lift <<< deleteSolar