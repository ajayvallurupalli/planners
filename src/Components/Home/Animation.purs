module Components.Home.Animation where

import Prelude

import Color (Color, rgba)
import Control.Monad.Rec.Class (Step(..), tailRecM)
import Data.Array (cons, foldMap, take)
import Data.Int (round, toNumber)
import Data.Monoid.Additive (Additive(..))
import Data.Newtype (alaF)
import Data.Number (abs, pi, sqrt)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Ref (Ref, read, write)
import Graphics.Canvas.Free (CanvasT, beginPath, bezierCurveTo, getHeight, getWidth, moveTo, rotate, setLineWidth, setStrokeColor, stroke, translate, withContext)
import Web.HTML.Window.AnimationFrame (DOMHighResTimestamp(..))

root3 :: Number
root3 = sqrt 3.0

-- the normal mod for numbers is just const 0 lol
-- im sure theres a math reason but its still annoying
mod' :: Number -> Number -> Number
mod' x y = toNumber $ round x `mod` round y

-- height amplitude speed frequency 
sinWave :: ∀ m
  . { length :: Number, offset :: Number
    , amplitude :: Number, speed :: Number
    , tick :: Number, waveLength :: Number} 
  -> CanvasT m Unit
sinWave {length, offset, amplitude, speed, tick, waveLength} = tailRecM go (-2.0)
  where 
    half = waveLength / 2.0
    cpX = half * 0.42
    cpY = amplitude * 1.33
    go t = do
      withContext do 
        beginPath
        translate {translateX: (offset + t * waveLength + ((tick / speed) `mod'` waveLength)), translateY: 0.0}
        moveTo {x: 0.0, y: 0.0}
        bezierCurveTo { cp1x: cpX, cp1y: (-cpY) 
                      , cp2x: half - cpX,cp2y: (-cpY)
                      , x: half, y: 0.0
                      }
        bezierCurveTo { cp1x: half + cpX, cp1y: cpY
                      , cp2x: waveLength - cpX,cp2y: cpY
                      , x: waveLength, y: 0.0
                      }
        stroke

        if (t + 1.0) * waveLength > length then pure $ Done unit 
        else pure $ Loop $ t + 1.0

sinWave' :: ∀ m
          . { offsetX :: Number, offsetY :: Number
            , width :: Number, height :: Number
            , amplitude :: Number, speed :: Number
            , waveLength :: Number, tick :: Number
            , lineWidth :: Number, color :: Color} 
          -> CanvasT m Unit
sinWave' {offsetX, offsetY, width, lineWidth, color, height, amplitude, speed, waveLength, tick} = 
  withContext do 
    translate { translateX: (width - offsetX) / 2.0, translateY: 0.0}
    rotate $ pi / 2.0 
    setLineWidth lineWidth
    setStrokeColor color 
    sinWave { length: height, amplitude, speed, waveLength, tick: tick, offset: offsetY}

pushOff :: ∀ a. Int -> a -> Array a -> Array a
pushOff size x f = cons x (take size f)



animation :: ∀ m. MonadEffect m => Number -> Ref (Array Number)-> DOMHighResTimestamp -> CanvasT m Unit 
animation stretch test (DOMHighResTimestamp t) = do
  height <- getHeight 
  width <- getWidth

  stretches <- liftEffect $ read test
  let stretches' = pushOff 100 (clamp (-5000.0) 5000.0 stretch) stretches
  liftEffect $ write stretches' test

  -- max stuff cuts it if its less than 7.0
  let stretch' = (max 10.0 $ abs (alaF Additive foldMap identity stretches') / 200.0) - 10.0 

  withContext do
    translate { translateX: -5.0, translateY: 0.0} -- it feels a little offcenter otherwise. 
    sinWave'  { height, width
              , speed: 40.0, waveLength: 500.0 + stretch'
              , offsetY: 500.0, offsetX: 170.0 
              , amplitude: 60.0, color: rgba 8 214 160 0.3 -- emerald
              , lineWidth: 60.0, tick: t}

    sinWave'  { height, width
              , speed: 18.0, waveLength: 600.0 + stretch'
              , offsetY: 0.0, offsetX: (-170.0) 
              , amplitude: 40.0, color: rgba 2 195 189 0.3 -- blue
              , lineWidth: 60.0, tick: t}

    sinWave'  { height, width
              , speed: -50.0, waveLength: 800.0 + stretch'
              , offsetY: 20.0, offsetX: 0.0 
              , amplitude: 75.0, color: rgba 255 170 188 0.5 -- pink
              , lineWidth: 90.0, tick: t}

    sinWave'  { height, width
              , speed: -35.0, waveLength: 700.0 + stretch'
              , offsetY: 200.0, offsetX: 0.0 
              , amplitude: 75.0, color: rgba 172 171 228 0.5 -- purple
              , lineWidth: 80.0, tick: t}

