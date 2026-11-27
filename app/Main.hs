module Main (main) where

import Equation (equationToTask, genSecondRootEq)
import System.Random (newStdGen, StdGen)
import System.Environment (getArgs)
import Geometry
  ( circleTaskToString
  , genCircleTask
  , triangleTaskToString
  , genTriangleTask
  )

main :: IO ()
main = do
  g <- newStdGen
  args <- getArgs

  case args of
    ["triangle", templateStr] ->
      generateAndPrint 1 g templateStr genTriangle

    ["triangle", templateStr, countStr] ->
      generateAndPrint (read countStr) g templateStr genTriangle

    ["circle", templateStr] ->
      generateAndPrint 1 g templateStr genCircle

    ["circle", templateStr, countStr] ->
      generateAndPrint (read countStr) g templateStr genCircle

    _ -> putStrLn "Usage:\n  triangle <template> [count]\n  circle   <template> [count]"

  where
    genTriangle :: StdGen -> Int -> (String, StdGen)
    genTriangle gen template =
      let (tri, gen') = genTriangleTask gen
      in (triangleTaskToString tri template, gen')

    genCircle :: StdGen -> Int -> (String, StdGen)
    genCircle gen template =
      let (circ, gen') = genCircleTask gen (3, 25) 3.14
      in (circleTaskToString circ template, gen')

generateAndPrint :: Int -> StdGen -> String -> (StdGen -> Int -> (String, StdGen)) -> IO ()
generateAndPrint count g templateStr generator =
  let template = read templateStr :: Int
      go gen =
        let (task, gen') = generator gen template
        in task : go gen'
  in mapM_ putStrLn $ take count $ go g