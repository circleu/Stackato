module Main where

import System.Environment (getArgs)
import Text.Megaparsec (parse, errorBundlePretty)
import qualified Parser as P


main :: IO ()
main = do
    args <- getArgs
    if length args < 2 then putStrLn "usage ./stackato <input> <output>"
    else do
        src <- readFile $ head args
        case parse P.parse "stackato" src of
            Left err -> putStrLn $ errorBundlePretty err
            Right parsed -> print parsed