module Main where

import Text.Read (readMaybe)
import System.Random (randomRIO)

printWelcome :: IO ()
printWelcome = putStrLn "Let's play a game! Choose a number between 1 and 100, type 'quit' to exit."

getRandomInteger :: Int -> Int -> IO Int
getRandomInteger min' max' =
    randomRIO (min', max')

gameLoop :: Int -> IO ()
gameLoop target = do
    input <- getLine
    if input `elem` ["quit", "q"]
        then putStrLn "Thanks for playing!"
        else do
            newTarget <- processInput input target
            gameLoop newTarget

processInput :: String -> Int -> IO Int
processInput input target = do
    let parsed = readMaybe input :: Maybe Int
    case parsed of
        Just n | n == target -> do
            putStrLn "Congratulations! You've guessed the number!"
            getRandomInteger 1 100
        _ -> do
            putStrLn $ feedback parsed
            return target
    where
        feedback (Just n)
            | n < 1 || n > 100 = "Please choose a number between 1 and 100."
            | n < target = "Too low! Try again."
            | n > target = "Too high! Try again."
        feedback _ = "Invalid input. Please enter a number or 'quit'."

main :: IO ()
main = do
    printWelcome
    newTarget <- getRandomInteger 1 100
    gameLoop newTarget
