module Main where

import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game
import System.Random
import Data.List (foldl')

type Point2D = (Float, Float)
type Vector2D = (Float, Float)

data Particle = Particle
  { pPos :: Point2D
  , pVel :: Vector2D
  , pRadius :: Float
  , pMass :: Float
  }

data GameState = GameState
  { pistonX :: Float
  , pistonPrevX :: Float
  , dragMode :: Bool
  , particles :: [Particle]
  , boxLeft :: Float
  , boxRightMax :: Float
  , boxTop :: Float
  , boxBottom :: Float
  , rng :: StdGen
  }

-- =====================
-- CONST
-- =====================

wallRestitution = 0.7
particleRestitution = 0.7
epsilon = 0.001

-- =====================
-- INIT
-- =====================

initialState =
  GameState 400 400 False initParticles (-400) 450 280 (-280) (mkStdGen 42)

initParticles =
  [ Particle (x,y) (vx,vy) 6 1
  | (x,y,vx,vy) <-
      [(-200,100,150,50),(0,0,-120,80),(100,-100,90,140)]
  ]

-- =====================
-- MAIN
-- =====================

main =
  play
    (InWindow "Gas" (1000,700) (100,100))
    black
    60
    initialState
    drawGame
    handleEvent
    stepSim

-- =====================
-- INPUT
-- =====================

handleEvent (EventKey (Char '+') Down _ _) gs = addParticles 1 gs
handleEvent (EventKey (Char '=') Down _ _) gs = addParticles 1 gs
handleEvent (EventKey (Char '-') Down _ _) gs =
  gs { particles = drop 1 (particles gs) }

handleEvent (EventKey (MouseButton LeftButton) Down _ (x,_)) gs =
  if abs (x - pistonX gs) < 20 then gs { dragMode = True } else gs

handleEvent (EventKey (MouseButton LeftButton) Up _ _) gs =
  gs { dragMode = False }

handleEvent (EventMotion (x,_)) gs
  | dragMode gs = gs { pistonX = clamp (-340) 450 x }
  | otherwise = gs

handleEvent _ gs = gs

clamp lo hi x = max lo (min hi x)

-- =====================
-- ADD PARTICLES
-- =====================

addParticles n gs =
  let (ps,g) = go n (particles gs) (rng gs)
  in gs { particles = ps, rng = g }
  where
    go 0 acc gen = (acc, gen)
    go k acc gen =
      let (x,g1) = randomR (-350, pistonX gs - 20) gen
          (y,g2) = randomR (-250,250) g1
          (vx,g3) = randomR (-200,200) g2
          (vy,g4) = randomR (-200,200) g3
          p = Particle (x,y) (vx,vy) 6 1
      in go (k-1) (p:acc) g4

-- =====================
-- SIM
-- =====================

stepSim dt gs =
  let pistonV = (pistonX gs - pistonPrevX gs) / dt
      ps = evolve dt (particles gs)
            (boxLeft gs, pistonX gs, boxTop gs, boxBottom gs, pistonV)
  in gs { particles = ps, pistonPrevX = pistonX gs }

evolve dt ps box =
  iterate (\xs -> stepSub (dt/2) box xs) ps !! 2

stepSub dt box =
  iterativeCollisionResolution
    . map (resolveWalls box)
    . map (move dt)

move dt p =
  let (x,y) = pPos p
      (vx,vy) = pVel p
  in p { pPos = (x+vx*dt, y+vy*dt) }

-- =====================
-- WALLS
-- =====================

resolveWalls (l,r,t,b,pv) p =
  let (x,y) = pPos p
      (vx,vy) = pVel p
      r0 = pRadius p

      (nx,nvx)
        | x-r0 < l = (l+r0, abs vx * wallRestitution)
        | x+r0 > r =
            let vr = vx - pv
                vr' = -vr * wallRestitution
            in (r-r0, vr'+pv)
        | otherwise = (x,vx)

      (ny,nvy)
        | y-r0 < b = (b+r0, abs vy * wallRestitution)
        | y+r0 > t = (t-r0, -abs vy * wallRestitution)
        | otherwise = (y,vy)

  in p { pPos=(nx,ny), pVel=(nvx,nvy) }

-- =====================
-- COLLISIONS
-- =====================

iterativeCollisionResolution ps =
  foldl' resolve ps [(i,j) | i <- [0..n-2], j <- [i+1..n-1]]
  where n = length ps

resolve acc (i,j) =
  let (l,p1:r1) = splitAt i acc
      (m,p2:r2) = splitAt (j-i-1) r1
      (a,b) = collide p1 p2
  in l++[a]++m++[b]++r2

collide p1 p2
  | distSq < epsilon = (p1,p2)
  | distSq > md*md = (p1,p2)
  | rel > 0 = sep
  | otherwise = (p1f,p2f)
  where
    (x1,y1)=pPos p1; (x2,y2)=pPos p2
    (vx1,vy1)=pVel p1; (vx2,vy2)=pVel p2

    dx=x2-x1; dy=y2-y1
    distSq=dx*dx+dy*dy
    dist=sqrt distSq
    md=pRadius p1 + pRadius p2

    nx=dx/dist; ny=dy/dist
    rvx=vx2-vx1; rvy=vy2-vy1
    rel=rvx*nx+rvy*ny

    imp = (-(1 + particleRestitution) * rel) / (1/pMass p1 + 1/pMass p2)

    ix=imp*nx; iy=imp*ny

    nv1=(vx1-ix, vy1-iy)
    nv2=(vx2+ix, vy2+iy)

    overlap=md-dist
    cx=overlap*nx*0.8
    cy=overlap*ny*0.8

    p1s=p1{pPos=(x1-cx,y1-cy)}
    p2s=p2{pPos=(x2+cx,y2+cy)}

    sep=(p1s,p2s)

    p1f=p1s{pVel=nv1}
    p2f=p2s{pVel=nv2}

-- =====================
-- DRAW
-- =====================

drawGame gs =
  Pictures
    [ Color (greyN 0.2) $ rectangleWire (r-l) (t-b)
        & Translate ((l+r)/2) ((t+b)/2)
    , Color red $ rectangleSolid 10 (t-b)
        & Translate r ((t+b)/2)
    , Pictures (map drawP (particles gs))
    ]
  where
    l=boxLeft gs; r=pistonX gs; t=boxTop gs; b=boxBottom gs

drawP p =
  let (x,y)=pPos p
      (vx,vy)=pVel p
      v=sqrt(vx*vx+vy*vy)
  in Translate x y $
       Color (speedColor v) $
         circleSolid (pRadius p)

speedColor v
  | v<80 = blue
  | v<150 = green
  | v<250 = yellow
  | otherwise = red

(&) = flip ($)