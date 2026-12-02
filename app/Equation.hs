module Equation ( genOneRootEq
                , genSecondRootEq
                , genEquationTask
                , equationToStr) where

import System.Random
import Data.Ratio ((%), numerator, denominator)

data Equation
  = OneRoot
      { k :: Integer
      , b :: Integer
      , x :: Integer
      }
  | TwoRoot
      { a  :: Integer
      , b  :: Integer
      , c  :: Integer
      , x1 :: Maybe Float
      , x2 :: Maybe Float
      }
  deriving (Show)

genOneRootEq :: StdGen -> Integer -> Integer -> Integer -> Integer -> (Equation, StdGen)
genOneRootEq g minK maxK minB maxB =
  let
    (k', g1) = randomR (minK, maxK) g

    candidates = [y | y <- [minB..maxB], k' /= 0, mod (negate y) k' == 0]
    (b', g2) = case candidates of
                 [] -> error "нет подходящих кандидатов"
                 xs -> let (i, g') = randomR (0, length xs - 1) g1
                       in (xs !! i, g')

    x' = (negate b') `div` k'
  in
    (OneRoot k' b' x', g2)

genSRootWithoutRootEq :: StdGen -> Integer -> Integer -> Integer -> Integer -> (Equation, StdGen)
genSRootWithoutRootEq g coeffA coeffB maxA maxB =
  let
    bound = max (abs maxA) (abs maxB)
    candidates = [cVal | cVal <- [negate (bound * bound) .. bound * bound]
                       , (coeffB*coeffB) - (4 * coeffA * cVal) < 0]
    (c', g') = case candidates of
                 [] -> error "нет подходящих кандидатов"
                 xs -> let (i, g'') = randomR (0, length xs - 1) g
                       in (xs !! i, g'')
  in
    (TwoRoot coeffA coeffB c' Nothing Nothing, g')

genSRootWithOneRootEq :: StdGen -> Integer -> Integer -> (Equation, StdGen)
genSRootWithOneRootEq g coeffA coeffB =
  let
    c'  = (coeffB * coeffB) `div` (4 * coeffA)
    x1' = fromIntegral (negate coeffB) / fromIntegral (2 * coeffA)
  in
    (TwoRoot coeffA coeffB c' (Just x1') Nothing, g)

niceDens :: [Integer]
niceDens = [1, 2, 4, 5, 8, 10, 16, 20, 25]

genNiceRoot :: StdGen -> Integer -> (Rational, StdGen)
genNiceRoot g maxAbs =
  let (di, g1) = randomR (0, length niceDens - 1) g
      den      = niceDens !! di
      (num, g2)= randomR (-maxAbs * den, maxAbs * den) g1
  in (fromIntegral num % den, g2)

genSRootWithTwoRootEq
  :: StdGen
  -> Integer                     -- maxAbsRoot
  -> (Integer, Integer)          -- a
  -> (Integer, Integer)          -- b
  -> (Integer, Integer)          -- c
  -> (Equation, StdGen)
genSRootWithTwoRootEq g0 maxAbsRoot (minA, maxA) (minB, maxB) (minC, maxC) =
  go g0 100
  where
    go _ 0 = error "не удалось найти уравнение с заданными ограничениями"
    go g attempts =
      let
        (r1, g1) = genNiceRoot g  maxAbsRoot
        (r2, g2) = genNiceRoot g1 maxAbsRoot

        -- (x - r1)(x - r2) = x² - (r1+r2)x + r1*r2
        s = r1 + r2
        p = r1 * r2

        den = lcm (denominator s) (denominator p)
        a0  = den
        b0  = negate $ numerator (s * (den % 1))
        c0  = numerator (p * (den % 1))

        (a, b, c) =
          if a0 < 0 then (-a0, -b0, -c0) else (a0, b0, c0)

        inRange x (lo, hi) = x >= lo && x <= hi
      in
        if inRange a (minA, maxA)
           && inRange b (minB, maxB)
           && inRange c (minC, maxC)
           && a /= 0
        then
          (TwoRoot a b c (Just $ fromRational r1) (Just $ fromRational r2), g2)
        else
          go g2 (attempts - 1)

genSecondRootEq
  :: StdGen
  -> Integer                     -- maxAbsRoot
  -> (Integer, Integer)          -- a
  -> (Integer, Integer)          -- b
  -> (Integer, Integer)          -- c
  -> (Equation, StdGen)
genSecondRootEq g maxAbsRoot (minA, maxA) (minB, maxB) (minC, maxC) =
  let
    (a', g1) = randomR (minA, maxA) g
    (b', g2) = randomR (minB, maxB) g1
    (haveX, g3) = randomR (0, 7) g2 :: (Int, StdGen)
  in
    case haveX of
      0 -> genSRootWithoutRootEq g3 a' b' maxA maxB
      1 -> genSRootWithOneRootEq g3 a' b'
      _ -> genSRootWithTwoRootEq g3 maxAbsRoot (minA, maxA) (minB, maxB) (minC, maxC)

getS :: Integer -> String
getS x'
      | x' > 0 = "+ " ++ (show x')
      | x' < 0 = "- " ++ (show . abs $ x')
      | otherwise = []

equationToStr :: Equation -> String
equationToStr (OneRoot k b _) =
  let kStr = case k of
               1  -> "x"
               -1 -> "-x"
               _  -> show k ++ "x"
      bStr = getS b
  in kStr ++ (if null bStr then "" else " " ++ bStr) ++ " = 0"

equationToStr (TwoRoot a b c _ _) =
  let aStr = case a of
               1  -> "x²"
               -1 -> "-x²"
               _  -> show a ++ "x²"

      bStr = case b of
               0  -> ""
               1  -> "+ x"
               -1 -> "- x"
               _  -> getS b ++ "x"

      cStr = getS c
  in aStr
     ++ (if null bStr then "" else " " ++ bStr)
     ++ (if null cStr then "" else " " ++ cStr)
     ++ " = 0"

genEquationTask :: StdGen -> Int -> (Equation, StdGen)
genEquationTask g n =
  case n of
    1 -> genOneRootEq g (-10) 10 (-10) 10
    2 -> genSecondRootEq g 20 (-20, 20) (-20, 20) (-60, 60)
    _ -> error "unknown eq type"