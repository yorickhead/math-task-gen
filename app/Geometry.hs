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
    s :: Float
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


genTriangleTask :: StdGen -> (Triangle, StdGen)
genTriangleTask g0 =
  let (typ, g1) = randomR (0 :: Int, 3) g0

      sideRange = (3.0, 15.0)
      angleRange = (20.0, 100.0)

      getS :: Float -> Float -> Float -> Float
      getS a' b' c' = sqrt (p * (p-a') * (p-b') * (p-c'))
        where p = (a' + b' + c') / 2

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
                   in (Triangle a' b' c' al' bl' cl' (getS a' b' c'), g4)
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
                   in (Triangle a' b' c' al' bl' cl' (getS a' b' c'), g4)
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
           in (Triangle a' b' c' al' bl' cl' (getS a' b' c'), g4)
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
                   in (Triangle a' b' c' al' bl' cl' (getS a' b' c'), g4)
                else go g4
        _ -> go g1

      (tri, gFinal) = go g1
  in (tri, gFinal)


triangleTaskToString :: Triangle -> Int -> String
triangleTaskToString t n = case n of
  ------------------------------------------------------------------
  -- 1. SSS → find angles
  ------------------------------------------------------------------
  1 -> mkSSS "angles"
  ------------------------------------------------------------------
  -- 2. AAA + one side → find other sides
  ------------------------------------------------------------------
  2 -> "Given a triangle with angles α = " ++ show (rnd' $ al t) ++
       "°, β = " ++ show (rnd' $ bl t) ++
       "°, γ = " ++ show (rnd' $ cl t) ++
       " and side a = " ++ show (rnd' $ a t) ++
       ", find the remaining sides b and c."
  ------------------------------------------------------------------
  -- 3. SAS → find the third side
  ------------------------------------------------------------------
  3 -> "Given a triangle with sides a = " ++ show (rnd' $ a t) ++
       ", b = " ++ show (rnd' $ b t) ++
       " and the included angle γ = " ++ show (rnd' $ cl t) ++
       "°, find side c."
  ------------------------------------------------------------------
  -- 4. SAS → find the remaining angles
  ------------------------------------------------------------------
  4 -> "Given a triangle with sides a = " ++ show (rnd' $ a t) ++
       ", b = " ++ show (rnd' $ b t) ++
       " and the included angle γ = " ++ show (rnd' $ cl t) ++
       "°, find angles α and β."
  ------------------------------------------------------------------
  -- 5. AAS / ASA → find the remaining sides
  ------------------------------------------------------------------
  5 -> "Given a triangle with side a = " ++ show (rnd' $ a t) ++
       ", angle α = " ++ show (rnd' $ al t) ++
       "° and angle β = " ++ show (rnd' $ bl t) ++
       "°, find sides b and c."
  ------------------------------------------------------------------
  -- 6. Find the area (Heron's formula) given three sides
  ------------------------------------------------------------------
  6 -> mkSSS "area"
  ------------------------------------------------------------------
  -- 7. Given two sides and a non-included angle (SSA ambiguous case)
  ------------------------------------------------------------------
  7 -> "Given a triangle with side a = " ++ show (rnd' $ a t) ++
       ", side b = " ++ show (rnd' $ b t) ++
       " and angle α = " ++ show (rnd' $ al t) ++
       "°, find the remaining elements (consider possible ambiguity)."
  ------------------------------------------------------------------
  -- 8. Given all three sides, find the largest angle
  ------------------------------------------------------------------
  8 -> "Given a triangle with sides a = " ++ show (rnd' $ a t) ++
       ", b = " ++ show (rnd' $ b t) ++
       ", c = " ++ show (rnd' $ c t) ++
       ", find the largest angle."
  ------------------------------------------------------------------
  -- 9. Given area and two sides, find the included angle
  ------------------------------------------------------------------
  9 -> "Given a triangle with area S = " ++ show (rnd' $ s t) ++
       ", side a = " ++ show (rnd' $ a t) ++
       " and side b = " ++ show (rnd' $ b t) ++
       ", find the included angle γ."
  ------------------------------------------------------------------
  -- 10. Given three angles, find the ratio of the sides
  ------------------------------------------------------------------
  10 -> "Given a triangle with angles α = " ++ show (rnd' $ al t) ++
        "°, β = " ++ show (rnd' $ bl t) ++
        "°, γ = " ++ show (rnd' $ cl t) ++
        ", find the ratio of the sides a : b : c."
  _ -> error "unknown triangle task template"
  where
    -- округление до 1 знака после запятой (как обычно в школьных задачах)
    rnd' :: Float -> Float
    rnd' = realToFrac . roundTo 1 . realToFrac

    mkSSS what =
      "Given a triangle with sides a = " ++ show (rnd' $ a t) ++
      ", b = " ++ show (rnd' $ b t) ++
      ", c = " ++ show (rnd' $ c t) ++
      ", find the " ++ what ++ "."


-- Circle

data Circle = Circle
  { radius :: Integer,
    area :: Float,
    lengthC :: Float
  }
  deriving (Show)

genCircleTask :: StdGen -> (Integer, Integer) -> Float -> (Circle, StdGen)
genCircleTask g rRange pi' =
  let (r, g') = randomR rRange g
      area'   = pi' * (fromInteger r ^ 2)
      lengthC' = 2 * pi' * fromInteger r
  in (Circle r area' lengthC', g')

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
