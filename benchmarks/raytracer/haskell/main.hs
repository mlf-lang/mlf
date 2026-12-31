{-# LANGUAGE BangPatterns #-}

module Main where

import qualified Data.ByteString as B
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hSetBinaryMode, stdout)

data Vec3 = Vec3 !Double !Double !Double

data Ball = Ball !Vec3 !Double !Int

data Hit = Hit !Double !Int

tMin, shadowEps :: Double
tMin = 1e-6
shadowEps = 1e-5

eye, up, light, highlight :: Vec3
eye = Vec3 0 0 0
up = Vec3 0 1 0
light = Vec3 (-0.48) 0.80 (-0.36)
highlight = Vec3 (-0.36) 0.48 (-0.80)

teal, coral, gold :: Ball
teal = Ball (Vec3 0.40 (-0.02) 5.85) 1.23 1
coral = Ball (Vec3 (-1.12) (-0.35) 4.30) 0.90 2
gold = Ball (Vec3 1.14 (-0.69) 3.95) 0.56 3

miss :: Hit
miss = Hit 1e30 0

sub :: Vec3 -> Vec3 -> Vec3
sub (Vec3 x y z) (Vec3 i j k) = Vec3 (x - i) (y - j) (z - k)

step :: Vec3 -> Double -> Vec3 -> Vec3
step (Vec3 x y z) t (Vec3 i j k) = Vec3 (x + t * i) (y + t * j) (z + t * k)

dot :: Vec3 -> Vec3 -> Double
dot (Vec3 x y z) (Vec3 i j k) = (x * i + y * j) + z * k

hitId :: Hit -> Int
hitId (Hit _ ident) = ident

-- Keep the first primitive on ties.
consider :: Hit -> Double -> Int -> Hit
consider best@(Hit bound _) t ident
  | tMin < t && t < bound = Hit t ident
  | otherwise = best

sphere :: Vec3 -> Vec3 -> Double -> Ball -> Hit -> Hit
sphere o d a (Ball center radius ident) best
  | disc < 0 = best
  | otherwise = consider best (if tMin < near then near else (half + root) / a) ident
  where
    v = sub center o
    half = dot v d
    c = dot v v - radius * radius
    disc = half * half - a * c
    root = sqrt disc
    near = (half - root) / a

trace :: Vec3 -> Vec3 -> Hit
trace o@(Vec3 _ oy _) d@(Vec3 _ dy _)
  | dy < 0 = consider best ((-1.25 - oy) / dy) 4
  | otherwise = best
  where
    a = dot d d
    first = sphere o d a teal miss
    second = sphere o d a coral first
    best = sphere o d a gold second

blocked :: Vec3 -> Vec3 -> Bool
blocked p n = hitId (trace (step p shadowEps n) light) /= 0

rgb :: Vec3 -> Int
rgb (Vec3 r g b) = (channel r * 256 + channel g) * 256 + channel b
  where
    channel = round . max 0 . min 255

normal :: Vec3 -> Ball -> Vec3
normal p (Ball center radius _) = step eye (1 / radius) (sub p center)

shade :: Vec3 -> Vec3 -> Vec3 -> Bool -> Int
shade p n base ground = rgb (step (Vec3 s s s) k base)
  where
    cosine = dot n light
    lit = cosine > 0 && not (blocked p n)
    k = if lit then 0.24 + 0.76 * cosine else 0.24
    square v = v * v
    h = max 0 (dot n highlight)
    s = if lit && not ground then 105 * square (square (square (square (square h)))) else 0

pixel :: Int -> Int -> Int -> Int -> Int
pixel x y w h = case trace eye d of
  Hit _ 0 -> rgb (step (Vec3 225 239 250) dy (Vec3 (-161) (-96) (-29)))
  Hit t ident ->
    let p = step eye t d
     in case ident of
          1 -> shade p (normal p teal) (Vec3 31 186 186) False
          2 -> shade p (normal p coral) (Vec3 255 88 61) False
          3 -> shade p (normal p gold) (Vec3 255 191 47) False
          _ -> shade p up (step (Vec3 241 249 255) dy (Vec3 48 36 17)) True
  where
    dx = (2 * (fromIntegral x + 0.5) - fromIntegral w) / fromIntegral h
    dy = 0.78 - 2 * (fromIntegral y + 0.5) / fromIntegral h
    d = Vec3 dx dy 1.75

checksum :: Int -> Int -> Int
checksum w h = loop 0 0 0
  where
    loop !x !y !acc
      | y == h = acc
      | x == w = loop 0 (y + 1) acc
      | otherwise = loop (x + 1) y ((acc * 65599 + pixel x y w h) `rem` 1000000007)

ppm :: Int -> Int -> IO ()
ppm w h = do
  hSetBinaryMode stdout True
  putStrLn ("P6\n" ++ show w ++ " " ++ show h ++ "\n255")
  let bytes c = map fromIntegral [c `quot` 65536, c `quot` 256, c]
  mapM_ (\y -> B.putStr (B.pack (concatMap (\x -> bytes (pixel x y w h)) [0 .. w - 1]))) [0 .. h - 1]

probes :: [Int]
probes =
  [ hitId (trace eye up),
    hitId (cast near (cast far miss)),
    hitId (cast far (cast near miss)),
    hitId (cast tie (cast near miss)),
    hitId (cast near (cast tie miss)),
    fromEnum (blocked (Vec3 0.4 (-1.25) 5.85) up),
    fromEnum (blocked (Vec3 (-5) (-1.25) 2) up),
    hitId (consider miss tMin 1),
    hitId (sphere (Vec3 0 0 3) z 1 near miss)
  ]
  where
    z = Vec3 0 0 1
    cast = sphere eye z 1
    far = Ball (Vec3 0 0 5) 1 1
    near = Ball (Vec3 0 0 3) 1 2
    tie = Ball (Vec3 0 0 4) 2 3

main :: IO ()
main = do
  args <- getArgs
  case args of
    [size, mode] | size `elem` ["smoke", "full"] -> do
      let w = if size == "smoke" then 96 else 1920
          h = w * 9 `quot` 16
      case mode of
        "probe" -> putStrLn (unwords (map show probes))
        "check" -> print (checksum w h)
        "ppm" -> ppm w h
        _ -> exitWith (ExitFailure 2)
    _ -> exitWith (ExitFailure 2)
