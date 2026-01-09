module Components.Widgets.Widgets where

import Components.Widgets.Counter as Counter
import Data.Array ((:))
import Data.Icon (Icon)
import Data.Unity (GenericStar, mkGenericStar)

allWidgets :: Array {name :: String, photo :: Icon, state :: GenericStar}
allWidgets = {name: Counter.name, photo: Counter.icon, state: mkGenericStar Counter.emptyState} : []