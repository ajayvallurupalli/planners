module Data.Key where

import Prelude

import Control.Biapply (biapply)
import Data.Foldable (and)
import Data.Newtype (class Newtype)
import Data.String (toLower)
import Data.Tuple (uncurry)
import Data.Tuple.Nested ((/\))
import Web.UIEvent.KeyboardEvent (KeyboardEvent, altKey, ctrlKey, metaKey, shiftKey)
import Web.UIEvent.KeyboardEvent (key) as KE

-- I could make a unified type for all the different buttons on the keyboard
-- But I think using String is a lot easier, even if it gives possibilities for mistakes
-- Strings all are case insensitive though, so shift should be used if caps are needed

data KeyFormat = Windows | Mac

class KeyLayout a where
  shift   :: a -> Boolean 
  meta    :: a -> Boolean 
  control :: a -> Boolean
  alt     :: a -> Boolean
  key     :: a -> String 

class (KeyLayout a) <= FromKeyLayout a where 
  make :: Boolean -> Boolean -> Boolean -> Boolean -> String -> a 

newtype WindowsFormat = WindowsFormat 
  {shift :: Boolean, windows :: Boolean, control :: Boolean, alt :: Boolean, key :: String}

derive instance Newtype WindowsFormat _ 
derive newtype instance Eq WindowsFormat 
derive newtype instance Ord WindowsFormat

instance KeyLayout WindowsFormat where
  shift   (WindowsFormat x) = x.shift
  meta    (WindowsFormat x) = x.windows
  control (WindowsFormat x) = x.control
  alt     (WindowsFormat x) = x.alt
  key     (WindowsFormat x) = x.key

instance FromKeyLayout WindowsFormat where
  make shift meta control alt key = WindowsFormat { shift, windows: meta, control: control, alt, key}

newtype MacFormat = MacFormat 
  { shift :: Boolean, command :: Boolean, control :: Boolean, alt :: Boolean, key :: String}

derive instance Newtype MacFormat _ 
derive newtype instance Eq MacFormat 
derive newtype instance Ord MacFormat

instance KeyLayout MacFormat where
  shift   (MacFormat x) = x.shift
  control (MacFormat x) = x.command
  meta    (MacFormat x) = x.control
  alt     (MacFormat x) = x.alt
  key     (MacFormat x) = x.key

instance FromKeyLayout MacFormat where
  make shift meta control alt key = MacFormat { shift, command: control, control: meta, alt, key}

instance KeyLayout KeyboardEvent where
  shift    = shiftKey
  control  = ctrlKey 
  meta     = metaKey
  alt      = altKey
  key      = KE.key

convert :: ∀ a b. KeyLayout a => FromKeyLayout b => a -> b
convert x = make (shift x) (control x) (meta x) (alt x) (key x)

emptyMacKeyPattern :: { shift :: Boolean, command :: Boolean, control :: Boolean, alt :: Boolean, key :: String}
emptyMacKeyPattern =  { shift: false, command: false, control: false, alt: false, key: ""}

emptyWindowsFormatKeyPattern :: {shift :: Boolean, windows :: Boolean, control :: Boolean, alt :: Boolean, key :: String}
emptyWindowsFormatKeyPattern = {shift: false, windows: false, control: false, alt: false, key: ""}

undoKey :: MacFormat
undoKey = MacFormat emptyMacKeyPattern { key = "z", command = true}

redoKey :: MacFormat
redoKey = MacFormat emptyMacKeyPattern { key = "z", command = true, shift = true}

toMacFormat :: ∀ a. KeyLayout a => a -> MacFormat 
toMacFormat x = MacFormat {shift: shift x, command: control x, control: meta x, alt: alt x, key: key x}

toWindowsFormat :: ∀ a. KeyLayout a => a -> WindowsFormat 
toWindowsFormat x = WindowsFormat {shift: shift x, windows: meta x, control: control x, alt: alt x, key: key x}

matchKey :: ∀ a b. KeyLayout a => KeyLayout b => a -> b -> Boolean
matchKey my comp = const ((toLower $ key my) == (toLower $ key comp)) && -- can't be part of below since its string
  and $ (uncurry eq) <$> (flip biapply) (my /\ comp) <$> --cinema (don't you dare think about the code gen)
  [ (shift   /\  shift)
  , (meta    /\   meta) 
  , (control /\ control)
  , (alt     /\    alt)]

matchEvent :: ∀ a b. KeyLayout a => FromKeyLayout b => a -> b -> KeyboardEvent -> Boolean 
matchEvent x _ ke = matchKey ((convert x) :: b) ke 

matchEvent' :: ∀ a. KeyLayout a => KeyFormat -> a -> KeyboardEvent -> Boolean 
matchEvent' Windows x ke = matchKey ((convert x) :: WindowsFormat) ke 
matchEvent' Mac     x ke = matchKey ((convert x) :: MacFormat  ) ke 