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
    , Translate 0 (-400) graphs  -- Перемещаем графики вниз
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
      in Translate (-470) 315 $
           Scale 0.16 0.16 $
             Color black $
               Text $
                 "Particles: " ++ show n
                 ++ "   Avg KE: " ++ show ke
                 ++ "   Width: " ++ show width
                 ++ "   P: " ++ show pr
                 ++ "   [+/- add remove]"

    graphs =
      let revSpeed = reverse (speedHistory gs)
          revTemp  = reverse (tempHistory gs)
          revPress = reverse (pressureHistory gs)
          -- Графики теперь рисуются относительно нового центра (после Translate)
          -- поэтому используем координаты в локальной системе
          graphY1 = 60   -- верхний график (скорость)
          graphY2 = 25   -- средний график (температура)
          graphY3 = -10  -- нижний график (давление)
      in Pictures
           [ drawGraph "Speed"    revSpeed  (-400) 400 graphY1 (graphY1 + 30) (makeColorI 80 160 255 255)
           , drawGraph "Temp"     revTemp   (-400) 400 graphY2 (graphY2 + 30) (makeColorI 255 180 60 255)
           , drawGraph "Pressure" revPress  (-400) 400 graphY3 (graphY3 + 30) (makeColorI 255 80 80 255)
           ]

speedColor :: Float -> Color
speedColor v
  | v < 80    = makeColorI 80 160 255 255
  | v < 140   = makeColorI 80 220 180 255
  | v < 220   = makeColorI 255 200 70 255
  | otherwise = makeColorI 255 100 90 255

-- =========================
-- GRAPH DRAWING
-- =========================

drawGraph :: String -> [Float] -> Float -> Float -> Float -> Float -> Color -> Picture
drawGraph name values xL xR yB yT col =
  let
    axisLine = Color (greyN 0.4) $ Line [(xL, yB), (xR, yB)]
    label = Translate (xL - 30) ((yB + yT)/2) $ Scale 0.1 0.1 $ Color col $ Text name

    plot = case values of
      [] -> Blank
      _ ->
        let n = length values
            minV = minimum values
            maxV = maximum values
            range = if maxV == minV then 1 else maxV - minV
            margin = range * 0.1
            dispMin = minV - margin
            dispMax = maxV + margin
            scaleY v = yB + (yT - yB) * ((v - dispMin) / (dispMax - dispMin))
            xs = map fromIntegral [0 .. n-1]
            pts = zipWith (\i v -> ( xL + (xR - xL) * (i / fromIntegral (max 1 (n-1)))
                                   , scaleY v )) xs values
        in Color col $ Line pts

    currentLabel = case values of
      [] -> Blank
      (v:_) ->
        let n = length values
            minV = minimum values
            maxV = maximum values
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
      currentWidth = pistonX gs - boxLeft gs
      speedScale = (initWidth gs / currentWidth) ** (1/3 :: Float)
      baseSpeed = 150
      adjustedSpeed = baseSpeed * speedScale
      (vx, g3) = randomR (-adjustedSpeed, adjustedSpeed) g2
      (vy, g4) = randomR (-adjustedSpeed, adjustedSpeed) g3
      p = Particle (x, y) (vx, vy) 10 1
  in gs { particles = p : particles gs, rng = g4 }

removeParticle :: GameState -> GameState
removeParticle gs =
  gs { particles = if null (particles gs) then [] else tail (particles gs) }

-- =========================
-- SIMULATION
-- =========================

stepSim :: Float -> GameState -> GameState
stepSim dt gs =
  let currentWidth = pistonX gs - boxLeft gs
      targetAvgSpeed = initAvgSpeed gs * (initWidth gs / currentWidth) ** (3 :: Float)
      currentAvgSpeed = avgSpeed (particles gs)
      scaleFactor = if currentAvgSpeed == 0 then 1.0
                    else targetAvgSpeed / currentAvgSpeed
      scaledPs = map (scaleVelocity scaleFactor) (particles gs)
      (finalPs, impulseSum) = evolve dt scaledPs (boxLeft gs, pistonX gs, boxTop gs, boxBottom gs)
      height = boxTop gs - boxBottom gs
      pressure = if dt > 0 && height > 0 then impulseSum / (dt * height) else 0
      spd = avgSpeed finalPs
      tmp = averageKinetic finalPs
      maxHist = 200
      newSpeedHist = take maxHist (spd : speedHistory gs)
      newTempHist = take maxHist (tmp : tempHistory gs)
      newPressHist = take maxHist (pressure : pressureHistory gs)
  in gs { particles       = finalPs
        , pistonPrevX     = pistonX gs
        , currentPressure = pressure
        , speedHistory    = newSpeedHist
        , tempHistory     = newTempHist
        , pressureHistory = newPressHist
        }
  where
    scaleVelocity factor p = p { pVel = (vx * factor, vy * factor) }
      where (vx, vy) = pVel p

evolve :: Float -> [Particle] -> (Float, Float, Float, Float) -> ([Particle], Float)
evolve dt ps box =
  let maxSpeed = maximum (1 : [sqrt (vx*vx + vy*vy) | p <- ps, let (vx, vy) = pVel p])
      subSteps = max 1 (ceiling (maxSpeed * dt / 8))
      subDt = dt / fromIntegral subSteps
      stepFunc (currentPs, accImp) _ =
        let (newPs, imp) = stepSub subDt box currentPs
        in (newPs, accImp + imp)
  in foldl' stepFunc (ps, 0) [1..subSteps]

stepSub :: Float -> (Float, Float, Float, Float) -> [Particle] -> ([Particle], Float)
stepSub dt box ps =
  let moved = map (moveParticle dt) ps
      (resolved, impulses) = unzip $ map (resolveWalls box) moved
      totalImpulse = sum impulses
      final = iterativeCollisionResolution resolved
  in (final, totalImpulse)

moveParticle :: Float -> Particle -> Particle
moveParticle dt p =
  let (x, y) = pPos p
      (vx, vy) = pVel p
  in p { pPos = (x + vx * dt, y + vy * dt) }

resolveWalls :: (Float, Float, Float, Float) -> Particle -> (Particle, Float)
resolveWalls (left, right, topY, botY) p =
  let (x, y) = pPos p
      (vx, vy) = pVel p
      r = pRadius p
      impulseLeft = if x - r < left then pMass p * (abs vx - vx) else 0
      (nx, nvx)
        | x - r < left  = (left + r, abs vx)
        | x + r > right = (right - r, -abs vx)
        | otherwise     = (x, vx)
      (ny, nvy)
        | y - r < botY  = (botY + r, abs vy)
        | y + r > topY  = (topY - r, -abs vy)
        | otherwise     = (y, vy)
  in (p { pPos = (nx, ny), pVel = (nvx, nvy) }, impulseLeft)

-- =========================
-- COLLISIONS (FIXED)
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