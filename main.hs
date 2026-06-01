module Main where

import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game
import Data.List (foldl')
import System.Random (StdGen, mkStdGen, randomR)

type Point2D = (Float, Float)
type Vector2D = (Float, Float)

data Particle = Particle
  { pPos    :: Point2D
  , pVel    :: Vector2D
  , pRadius :: Float
  , pMass   :: Float
  } deriving (Show)

data GameState = GameState
  { pistonX         :: Float
  , pistonPrevX     :: Float
  , pistonVelocity  :: Float
  , dragMode        :: Bool
  , particles       :: [Particle]
  , boxLeft         :: Float
  , boxRightMax     :: Float
  , boxTop          :: Float
  , boxBottom       :: Float
  , rng             :: StdGen
  , initWidth       :: Float
  , initAvgSpeed    :: Float
  , currentPressure :: Float
  , speedHistory    :: [Float]
  , tempHistory     :: [Float]
  , pressureHistory :: [Float]
  , timeAccum       :: Float
  , speedAccum      :: Float
  , tempAccum       :: Float
  , pressureAccum   :: Float
  , sampleCount     :: Int
  , maxSpeed        :: Float
  }

windowWidth, windowHeight :: Int
windowWidth  = 1000
windowHeight = 700

boxLeftC, boxRightInit, boxTopC, boxBottomC :: Float
boxLeftC     = -400
boxRightInit = 400
boxTopC      = 280
boxBottomC   = -280

minPistonX, maxPistonX :: Float
minPistonX = boxLeftC + 60
maxPistonX = 450

initialState :: GameState
initialState =
  let ps = initParticles
      iw = boxRightInit - boxLeftC
      ias = avgSpeed ps
  in GameState
    { pistonX         = boxRightInit
    , pistonPrevX     = boxRightInit
    , pistonVelocity  = 0
    , dragMode        = False
    , particles       = ps
    , boxLeft         = boxLeftC
    , boxRightMax     = maxPistonX
    , boxTop          = boxTopC
    , boxBottom       = boxBottomC
    , rng             = mkStdGen 42
    , initWidth       = iw
    , initAvgSpeed    = ias
    , currentPressure = 0
    , speedHistory    = []
    , tempHistory     = []
    , pressureHistory = []
    , timeAccum       = 0
    , speedAccum      = 0
    , tempAccum       = 0
    , pressureAccum   = 0
    , sampleCount     = 0
    , maxSpeed        = 2500
    }

initParticles :: [Particle]
initParticles =
  [ Particle (x, y) (vx, vy) 10 1
  | (x, y, vx, vy) <-
      [ (-200, 100, 150, 50)
      , (-100, -50, -120, 100)
      , (0, 150, 80, -90)
      , (150, 0, -60, 130)
      , (200, -100, 110, -70)
      , (-150, -150, -90, -40)
      , (50, 80, 100, -110)
      , (-80, -30, -80, 120)
      ]
  ]

avgSpeed :: [Particle] -> Float
avgSpeed [] = 0
avgSpeed ps =
  sum [sqrt (vx*vx + vy*vy) | p <- ps, let (vx, vy) = pVel p]
    / fromIntegral (length ps)

averageKinetic :: [Particle] -> Float
averageKinetic [] = 0
averageKinetic ps =
  sum [0.5 * pMass p * (vx*vx + vy*vy) | p <- ps, let (vx, vy) = pVel p]
    / fromIntegral (length ps)

main :: IO ()
main = play
  (InWindow "Идеальный газ с поршнем" (windowWidth, windowHeight) (100, 50))
  (makeColorI 245 248 255 255)
  60
  initialState
  drawGame
  handleEvent
  stepSim

-- =========================
-- DRAWING
-- =========================

drawGame :: GameState -> Picture
drawGame gs =
  Pictures
    [ background
    , chamber
    , piston
    , pistonHandle
    , particlesPicture (particles gs)
    , hud
    , Translate 0 (-400) graphs
    ]
  where
    left   = boxLeft gs
    right  = pistonX gs
    topY   = boxTop gs
    botY   = boxBottom gs

    background =
      Color (makeColorI 235 242 255 255) $
        rectangleSolid 2000 2000

    chamber =
      Pictures
        [ Color (greyN 0.15) $ Translate ((left + right)/2) ((topY + botY)/2) $
            rectangleWire (right - left) (topY - botY)
        ]

    piston =
      Color (makeColorI 60 60 70 255) $
        Polygon
          [ (right - 6, botY)
          , (right + 6, botY)
          , (right + 6, topY)
          , (right - 6, topY)
          ]

    pistonHandle =
      Translate (right + 18) (topY + 20) $
        Color (makeColorI 220 70 70 255) $
          ThickCircle 4 10

    particlesPicture ps =
      Pictures
        [ Translate x y $
            Color (speedColor (sqrt (vx*vx + vy*vy))) $
              circleSolid (pRadius p)
        | p <- ps
        , let (x, y) = pPos p
        , let (vx, vy) = pVel p
        ]

    hud =
      let n = length (particles gs)
          ke = round (averageKinetic (particles gs))
          width = round (pistonX gs - boxLeft gs)
          pr = round (currentPressure gs)
          pv = pistonVelocity gs
          pvDisplay = (fromIntegral (round (pv * 10)) :: Float) / 10
          mxSpd = maxSpeed gs
      in Translate (-470) 315 $
           Scale 0.16 0.16 $
             Color black $
               Text $
                 "Particles: " ++ show n
                 ++ "   Avg KE: " ++ show ke
                 ++ "   Width: " ++ show width
                 ++ "   P: " ++ show pr
                 ++ "   PistonV: " ++ show pvDisplay
                 ++ "   MaxSpeed: " ++ show mxSpd
                 ++ "   [+/- add remove] [1-9 max speed]"

    graphs =
      let -- Не переворачиваем списки, чтобы первый элемент был самым новым
          graphY1 = 60
          graphY2 = 25
          graphY3 = -10
      in Pictures
           [ drawGraph "Speed"    (speedHistory gs)    (-400) 400 graphY1 (graphY1 + 30) (makeColorI 80 160 255 255)
           , drawGraph "Temp"     (tempHistory gs)     (-400) 400 graphY2 (graphY2 + 30) (makeColorI 255 180 60 255)
           , drawGraph "Pressure" (pressureHistory gs) (-400) 400 graphY3 (graphY3 + 30) (makeColorI 255 80 80 255)
           ]

speedColor :: Float -> Color
speedColor v
  | v < 80    = makeColorI 80 160 255 255
  | v < 140   = makeColorI 80 220 180 255
  | v < 220   = makeColorI 255 200 70 255
  | v < 300   = makeColorI 255 150 50 255
  | v < 400   = makeColorI 255 80 40 255
  | otherwise = makeColorI 255 30 30 255

-- =========================
-- GRAPH DRAWING
-- =========================

drawGraph :: String -> [Float] -> Float -> Float -> Float -> Float -> Color -> Picture
drawGraph name values xL xR yB yT col =
  let
    axisLine = Color (greyN 0.4) $ Line [(xL, yB), (xR, yB)]
    label = Translate (xL - 30) ((yB + yT)/2) $ Scale 0.1 0.1 $ Color col $ Text name

    -- Строим график слева направо (от старых значений к новым)
    plot = case values of
      [] -> Blank
      _ ->
        let n = length values
            reversedValues = reverse values  -- Переворачиваем для отрисовки слева направо
            minV = minimum values
            maxV = maximum values
            range = if maxV == minV then 1 else maxV - minV
            margin = range * 0.1
            dispMin = minV - margin
            dispMax = maxV + margin
            scaleY v = yB + (yT - yB) * ((v - dispMin) / (dispMax - dispMin))
            xs = map fromIntegral [0 .. n-1]
            pts = zipWith (\i v -> ( xL + (xR - xL) * (i / fromIntegral (max 1 (n-1)))
                                   , scaleY v )) xs reversedValues
        in Color col $ Line pts

    -- Отображаем текущее значение (первый элемент списка - самое новое)
    currentLabel = case values of
      [] -> Blank
      (v:_) ->  -- v - это самое новое значение (голова списка)
        let minV = if null values then 0 else minimum values
            maxV = if null values then 1 else maximum values
            range = if maxV == minV then 1 else maxV - minV
            margin = range * 0.1
            dispMin = minV - margin
            dispMax = maxV + margin
            scaleY val = yB + (yT - yB) * ((val - dispMin) / (dispMax - dispMin))
        in Translate (xR + 20) (scaleY v) $ Scale 0.08 0.08 $ Color col $ Text (show (round v))
  in Pictures [axisLine, label, plot, currentLabel]

-- =========================
-- INPUT
-- =========================

handleEvent :: Event -> GameState -> GameState
handleEvent (EventKey (MouseButton LeftButton) Down _ (x, y)) gs
  | abs (x - pistonX gs) < 20 && y >= boxBottom gs && y <= boxTop gs =
      gs { dragMode = True }
  | otherwise = gs

handleEvent (EventKey (MouseButton LeftButton) Up _ _) gs =
  gs { dragMode = False }

handleEvent (EventMotion (x, _)) gs
  | dragMode gs = gs { pistonX = clamp minPistonX maxPistonX x }
  | otherwise = gs

handleEvent (EventKey (Char '+') Down _ _) gs = addParticle gs
handleEvent (EventKey (Char '=') Down _ _) gs = addParticle gs
handleEvent (EventKey (Char '-') Down _ _) gs = removeParticle gs

handleEvent (EventKey (Char '1') Down _ _) gs = gs { maxSpeed = 100 }
handleEvent (EventKey (Char '2') Down _ _) gs = gs { maxSpeed = 200 }
handleEvent (EventKey (Char '3') Down _ _) gs = gs { maxSpeed = 300 }
handleEvent (EventKey (Char '4') Down _ _) gs = gs { maxSpeed = 400 }
handleEvent (EventKey (Char '5') Down _ _) gs = gs { maxSpeed = 500 }
handleEvent (EventKey (Char '6') Down _ _) gs = gs { maxSpeed = 600 }
handleEvent (EventKey (Char '7') Down _ _) gs = gs { maxSpeed = 800 }
handleEvent (EventKey (Char '8') Down _ _) gs = gs { maxSpeed = 1000 }
handleEvent (EventKey (Char '9') Down _ _) gs = gs { maxSpeed = 1500 }
handleEvent (EventKey (Char '0') Down _ _) gs = gs { maxSpeed = 2000 }

handleEvent _ gs = gs

clamp :: Float -> Float -> Float -> Float
clamp lo hi x = max lo (min hi x)

-- =========================
-- PARTICLES
-- =========================

addParticle :: GameState -> GameState
addParticle gs =
  let gen = rng gs
      (x, g1) = randomR (boxLeft gs + 20, pistonX gs - 20) gen
      (y, g2) = randomR (boxBottom gs + 20, boxTop gs - 20) g1
      (vx, g3) = randomR (-150, 150) g2
      (vy, g4) = randomR (-150, 150) g3
      p = Particle (x, y) (vx, vy) 10 1
  in gs { particles = p : particles gs, rng = g4 }

removeParticle :: GameState -> GameState
removeParticle gs =
  gs { particles = if null (particles gs) then [] else tail (particles gs) }

limitSpeed :: Float -> Particle -> Particle
limitSpeed maxSpd p =
  let (vx, vy) = pVel p
      speed = sqrt (vx*vx + vy*vy)
  in if speed > maxSpd
     then let scale = maxSpd / speed
          in p { pVel = (vx * scale, vy * scale) }
     else p

-- =========================
-- SIMULATION
-- =========================

stepSim :: Float -> GameState -> GameState
stepSim dt gs =
  let pistonV = if dt > 0 then (pistonX gs - pistonPrevX gs) / dt else 0
      
      limitedPs = map (limitSpeed (maxSpeed gs)) (particles gs)
      
      (finalPs, impulseSum) = evolve dt pistonV limitedPs 
                                (boxLeft gs, pistonX gs, boxTop gs, boxBottom gs)
      
      finalLimitedPs = map (limitSpeed (maxSpeed gs)) finalPs
      
      height = boxTop gs - boxBottom gs
      
      pressure = if dt > 0 && height > 0 then impulseSum / (dt * height) else 0
      
      spd = avgSpeed finalLimitedPs
      tmp = averageKinetic finalLimitedPs
      
      newTimeAccum = timeAccum gs + dt
      newSpeedAccum = speedAccum gs + spd
      newTempAccum = tempAccum gs + tmp
      newPressureAccum = pressureAccum gs + pressure
      newSampleCount = sampleCount gs + 1
      
      (finalSpeedHist, finalTempHist, finalPressHist, finalTimeAccum, finalSpeedAccum, finalTempAccum, finalPressureAccum, finalSampleCount) =
        if newTimeAccum >= 1.0
        then
          let avgSpd = newSpeedAccum / fromIntegral newSampleCount
              avgTmp = newTempAccum / fromIntegral newSampleCount
              avgPrs = newPressureAccum / fromIntegral newSampleCount
              maxHist = 200
          in ( take maxHist (avgSpd : speedHistory gs)
             , take maxHist (avgTmp : tempHistory gs)
             , take maxHist (avgPrs : pressureHistory gs)
             , 0
             , 0
             , 0
             , 0
             , 0
             )
        else
          ( speedHistory gs
          , tempHistory gs
          , pressureHistory gs
          , newTimeAccum
          , newSpeedAccum
          , newTempAccum
          , newPressureAccum
          , newSampleCount
          )
      
  in gs { particles       = finalLimitedPs
        , pistonPrevX     = pistonX gs
        , pistonVelocity  = pistonV
        , currentPressure = pressure
        , speedHistory    = finalSpeedHist
        , tempHistory     = finalTempHist
        , pressureHistory = finalPressHist
        , timeAccum       = finalTimeAccum
        , speedAccum      = finalSpeedAccum
        , tempAccum       = finalTempAccum
        , pressureAccum   = finalPressureAccum
        , sampleCount     = finalSampleCount
        }

evolve :: Float -> Float -> [Particle] -> (Float, Float, Float, Float) -> ([Particle], Float)
evolve dt pistonV ps box =
  let maxSpeed = maximum (1 : [sqrt (vx*vx + vy*vy) | p <- ps, let (vx, vy) = pVel p])
      subSteps = max 1 (ceiling (maxSpeed * dt / 8))
      subDt = dt / fromIntegral subSteps
      stepFunc (currentPs, accImp) _ =
        let (newPs, imp) = stepSub subDt pistonV box currentPs
        in (newPs, accImp + imp)
  in foldl' stepFunc (ps, 0) [1..subSteps]

stepSub :: Float -> Float -> (Float, Float, Float, Float) -> [Particle] -> ([Particle], Float)
stepSub dt pistonV box ps =
  let moved = map (moveParticle dt) ps
      (resolved, impulses) = unzip $ map (resolveWalls pistonV box) moved
      totalImpulse = sum impulses
      final = iterativeCollisionResolution resolved
  in (final, totalImpulse)

moveParticle :: Float -> Particle -> Particle
moveParticle dt p =
  let (x, y) = pPos p
      (vx, vy) = pVel p
  in p { pPos = (x + vx * dt, y + vy * dt) }

resolveWalls :: Float -> (Float, Float, Float, Float) -> Particle -> (Particle, Float)
resolveWalls pistonV (left, right, topY, botY) p =
  let (x, y) = pPos p
      (vx, vy) = pVel p
      r = pRadius p
      m = pMass p

      (x1, vx1, impLeft)
        | x - r < left =
            let newVx = abs vx
                impulse = m * (newVx - vx)
            in (left + r, newVx, impulse)
        | otherwise =
            (x, vx, 0)

      (x2, vx2, impRight)
        | x1 + r > right =
            let newVx = 2 * pistonV - vx1
                impulse = m * (vx1 - newVx)
            in (right - r, newVx, impulse)
        | otherwise =
            (x1, vx1, impLeft)

      (y1, vy1)
        | y - r < botY =
            (botY + r, abs vy)
        | otherwise =
            (y, vy)

      (y2, vy2)
        | y1 + r > topY =
            (topY - r, -abs vy1)
        | otherwise =
            (y1, vy1)

  in ( p { pPos = (x2, y2), pVel = (vx2, vy2) }, impRight )

-- =========================
-- COLLISIONS
-- =========================

iterativeCollisionResolution :: [Particle] -> [Particle]
iterativeCollisionResolution ps = applyPasses 4 ps
  where
    applyPasses 0 xs = xs
    applyPasses n xs = applyPasses (n - 1) (oneCollisionPass xs)

oneCollisionPass :: [Particle] -> [Particle]
oneCollisionPass ps =
  foldl' resolvePair ps [(i, j) | i <- [0 .. length ps - 2], j <- [i+1 .. length ps - 1]]
  where
    resolvePair acc (i, j) =
      let (left, p1:rest1) = splitAt i acc
          (mid, p2:rest2) = splitAt (j - i - 1) rest1
          (np1, np2) = collideParticles p1 p2
      in left ++ [np1] ++ mid ++ [np2] ++ rest2

collideParticles :: Particle -> Particle -> (Particle, Particle)
collideParticles p1 p2
  | distSq == 0 || distSq > minDist * minDist = (p1, p2)
  | relVelAlongNormal > 0 = separatedOnly
  | otherwise = (p1Final, p2Final)
  where
    (x1, y1) = pPos p1
    (x2, y2) = pPos p2
    (vx1, vy1) = pVel p1
    (vx2, vy2) = pVel p2

    m1 = pMass p1
    m2 = pMass p2

    dx = x2 - x1
    dy = y2 - y1
    distSq = dx*dx + dy*dy
    dist = sqrt distSq

    minDist = pRadius p1 + pRadius p2

    nx = dx / dist
    ny = dy / dist

    rvx = vx2 - vx1
    rvy = vy2 - vy1

    relVelAlongNormal = rvx * nx + rvy * ny

    restitution = 1.0

    impulse =
      (-(1 + restitution) * relVelAlongNormal) / (1/m1 + 1/m2)

    ix = impulse * nx
    iy = impulse * ny

    nvx1 = vx1 - ix / m1
    nvy1 = vy1 - iy / m1
    nvx2 = vx2 + ix / m2
    nvy2 = vy2 + iy / m2

    overlap = minDist - dist
    correctionPercent = 0.8
    correction = max overlap 0 / (1/m1 + 1/m2) * correctionPercent

    cx = correction * nx
    cy = correction * ny

    p1Separated =
      p1 { pPos = (x1 - cx / m1, y1 - cy / m1) }

    p2Separated =
      p2 { pPos = (x2 + cx / m2, y2 + cy / m2) }

    separatedOnly = (p1Separated, p2Separated)

    p1Final =
      p1Separated { pVel = (nvx1, nvy1) }

    p2Final =
      p2Separated { pVel = (nvx2, nvy2) }