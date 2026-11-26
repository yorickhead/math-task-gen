module Main (main) where
import Equation (equationToTask, genSecondRootEq)
import System.Random (newStdGen)
import System.Environment (getArgs)
import Geometry (circleTaskToString, genCircleTask, triangleTaskToString, genTriangleTask)

main :: IO ()
main = do
    g <- newStdGen
    args <- getArgs
    case (args !! 0) of
        "triangle" ->
            putStrLn $ triangleTaskToString (genTriangleTask g) (read (args !! 1) :: Int)
        "circle" ->
            putStrLn $ circleTaskToString (genCircleTask g (100, 100) pi) (read (args !! 1) :: Int)
        _ -> putStrLn "bad args"