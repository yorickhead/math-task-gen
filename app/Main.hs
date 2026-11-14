module Main (main) where
import Equation (equationToTask, genSecondRootEq)
import System.Random (newStdGen)
import System.Environment (getArgs)
import Geometry (circleTaskToString, genCircleTask)

main :: IO ()
main = do
    g <- newStdGen
    args <- getArgs
    case (args !! 0) of
        "circle" ->
            putStrLn $ circleTaskToString (genCircleTask g (100, 100) pi) (read (args !! 1) :: Int)
        otherwise -> putStrLn "bad args"