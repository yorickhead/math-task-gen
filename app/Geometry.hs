module Geometry where

import System.Random

data Triangle = Triangle
  { -- sides
    a :: Float,
    b :: Float,
    c :: Float,
    -- angles (degrees)
    al :: Float,
    bl :: Float,
    cl :: Float,
    s :: Float,
    unknownX :: (Float, Float, Float)
  }
  deriving (Show)

roundTo :: Int -> Double -> Double
roundTo n x = (fromInteger $ round (x * (10 ^ n))) / (10.0 ^^ n)

rnd :: (Float, Float) -> StdGen -> (Float, StdGen)
rnd range g = randomR range g

-- degrees ↔ radians conversion
toRad :: Float -> Float
toRad x = x * pi / 180

toDeg :: Float -> Float
toDeg x = x * 180 / pi

checkTriangleTask :: Triangle -> (Float, Float, Float) -> Bool
checkTriangleTask triangle (x1, x2, x3) =
  let (x1', x2', x3') = unknownX triangle
      x1T = (x1 > (x1' - 1)) && (x1 < (x1' + 1))
      x2T = (x2 > (x2' - 1)) && (x2 < (x2' + 1))
      x3T = (x3 > (x3' - 1)) && (x3 < (x3' + 1))
   in x1T && x2T && x3T

genTriangleTask :: StdGen -> Triangle
genTriangleTask g0 =
  let (typ, g1) = randomR (0 :: Int, 3) g0

      sideRange = (3.0, 15.0)
      angleRange = (20.0, 100.0)

      go :: StdGen -> (Triangle, StdGen)
      go g = case typ of
        ----------------------------------------------------------------
        -- 0. SSS  (all sides known → find angles)
        ----------------------------------------------------------------
        0 ->
          let (a', g2) = rnd sideRange g
              (b', g3) = rnd sideRange g2
              (c', g4) = rnd sideRange g3
              valid = a' + b' > c' && a' + c' > b' && b' + c' > a'
           in if valid
                then
                  let -- law of cosines (acos returns radians → convert to degrees)
                      al' = toDeg $ acos $ (b' * b' + c' * c' - a' * a') / (2 * b' * c')
                      bl' = toDeg $ acos $ (a' * a' + c' * c' - b' * b') / (2 * a' * c')
                      cl' = toDeg $ acos $ (a' * a' + b' * b' - c' * c') / (2 * a' * b')
                   in (Triangle a' b' c' 0 0 0 0 (al', bl', cl'), g4)
                else go g4
        ----------------------------------------------------------------
        -- 1. AAA  (all angles known → find sides)
        --        Pick one side randomly, compute the others via law of sines
        ----------------------------------------------------------------
        1 ->
          let (al', g2) = rnd angleRange g
              (bl', g3) = rnd angleRange g2
              cl' = 180 - al' - bl'
           in if cl' > 15 && cl' < 150
                then
                  let (a', g4) = rnd sideRange g3 -- pick one side randomly
                      b' = a' * sin (toRad bl') / sin (toRad al')
                      c' = a' * sin (toRad cl') / sin (toRad al')
                   in (Triangle 0 0 0 al' bl' cl' 0 (a', b', c'), g4)
                else go g3
        ----------------------------------------------------------------
        -- 2. SAS  (two sides + included angle)
        ----------------------------------------------------------------
        2 ->
          let (a', g2) = rnd sideRange g
              (b', g3) = rnd sideRange g2
              (cl', g4) = rnd angleRange g3 -- angle between sides a and b

              -- law of cosines
              c' = sqrt $ a' * a' + b' * b' - 2 * a' * b' * cos (toRad cl')

              -- remaining angles
              al' = toDeg $ acos $ (b' * b' + c' * c' - a' * a') / (2 * b' * c')
              bl' = 180 - al' - cl'
           in (Triangle a' b' 0 0 0 cl' 0 (c', al', bl'), g4)
        ----------------------------------------------------------------
        -- 3. AAS / ASA  (side + two angles)
        ----------------------------------------------------------------
        3 ->
          let (a', g2) = rnd sideRange g
              (al', g3) = rnd angleRange g2
              (bl', g4) = rnd angleRange g3
              cl' = 180 - al' - bl'
           in if cl' > 15 && cl' < 150
                then
                  let b' = a' * sin (toRad bl') / sin (toRad al')
                      c' = a' * sin (toRad cl') / sin (toRad al')
                   in (Triangle a' 0 0 al' bl' 0 0 (cl', b', c'), g4)
                else go g4
        _ -> go g1

      (tri, _) = go g1
   in tri

-- Circle

data Circle = Circle
  { radius :: Integer,
    area :: Float,
    lengthC :: Float
  }
  deriving (Show)

genCircleTask :: StdGen -> (Integer, Integer) -> Float -> Circle
genCircleTask g rRange pi' =
  let (r, _) = randomR rRange g
      area' = pi' * ((fromInteger r) ^ 2)
      lengthC' = 2 * pi' * (fromInteger r)
   in Circle r area' lengthC'

circleTaskToString :: Circle -> Int -> String
circleTaskToString c n = case n of
  1 -> mk "radius"  "area"   (area c)
  2 -> mk "area"    "radius" (radius c)
  3 -> mk "length"  "radius" (radius c)
  4 -> mk "length"  "area"   (area c)
  5 -> mk "area"    "length" (lengthC c)
  6 -> mk "radius"  "length" (lengthC c)
  _ -> error "unknown circle task template"
  where
    mk what given val =
      "Given a circle, find the " ++ what ++
      " if the " ++ given ++ " is equal to " ++ show val ++
      " and pi is equal to 3.14"


-- Rectangle

data Rectangle = Rectangle
  { rectangleA :: Int,
    rectangleB :: Int,
    rectangleDSquared :: Int,
    rectangleArea :: Int
  }

genRectangleTask :: StdGen -> Int -> Int -> Rectangle
genRectangleTask g maxAbsA maxAbsB = 
  let (a', g1) = randomR (-maxAbsA, maxAbsA) g
      (b', _) = randomR (-maxAbsB, maxAbsB) g1
      d = (a'*a') + (b'*b')
      area' = a' * b'
  in
      Rectangle a' b' d area'

rectangleTaskToString :: Rectangle -> Int -> String
rectangleTaskToString r n = case n of
  1 -> mk "area" "a" "b" (rectangleA r) (rectangleB r)
  2 -> mk "d squared" "a" "b" (rectangleA r) (rectangleB r) 
  3 -> mk "b" "area" "a" (rectangleArea r) (rectangleA r)
  4 -> mk "a" "area" "b" (rectangleArea r) (rectangleB r)
  5 -> mk "b" "d squared" "a" (rectangleDSquared r) (rectangleA r) 
  6 -> mk "a" "d squared" "b" (rectangleDSquared r) (rectangleB r)
  _ -> error "unknown circle task template"
  where
    mk what given1 given2 val1 val2 =
      "Given a circle, find the " ++ what ++
      " if the " ++ given1 ++ " is equal to " ++ show val1 ++
      " and the " ++ given2 ++ " is equal to " ++ show val2
  
data Trapezoid = Trapezoid
  { trapezoidMidLine :: Float,
    trapezoidA :: Int,
    trapezoidB :: Int,

    trapezoidH :: Int
  }

  
genTrapezoidTask :: StdGen -> Int -> Int -> Int -> Trapezoid
genTrapezoidTask g maxA maxB maxD = 
  let
    (a, g1) = randomR (0, maxA) g
    (b, g2) = randomR (0, maxB) g1
    (h, g3) = randomR (0, maxD) g2

    mdLine = (((fromIntegral a)+(fromIntegral b))/2)
  in
    Trapezoid mdLine a b h 
