module Main where

import           Control.Monad (foldM)
import           Data.List (partition)
import           Fours
import           System.Environment (getArgs)
import           System.Exit (die, exitSuccess)
import           Text.Read (readMaybe)

main :: IO ()
main = do
    args <- getArgs
    if "--help" `elem` args
        then putStrLn usage >> exitSuccess
        else do
            (options, values) <- either die pure (parseOptions args)
            numbers <- either die pure (mapM (readNumber options) values)
            if length numbers < 2
                then die usage
                else putStrLn . unlines $
                    solveWithOptions options (init numbers) (last numbers)

parseOptions :: [String] -> Either String (Options, [String])
parseOptions args = do
    options <- foldM applyFlag defaultOptions flags
    Right (options, values)
  where
    (flags, values) = partition isFlag args
    isFlag ('-':'-':_) = True
    isFlag _ = False
    applyFlag options flag =
        case flag of
            "--factorial" -> Right (options { useFactorial = True })
            "--sqrt" -> Right (options { useSqrt = True })
            "--thrt" -> Right (options { useTqrt = True })
            "--float" -> Right (options { useFloatingPoint = True })
            _ -> Left ("Unknown option: " ++ flag ++ "\n" ++ usage)

readNumber :: Options -> String -> Either String Float
readNumber options input =
    case readMaybe input of
        Nothing -> Left ("Invalid number: " ++ input)
        Just number
            | isNaN number || isInfinite number ->
                Left ("Number must be finite: " ++ input)
            | not (useFloatingPoint options) &&
                number /= fromIntegral (round number :: Integer) ->
                Left ("Non-integer input requires --float: " ++ input)
            | otherwise -> Right number

usage :: String
usage = unlines
    [ "Usage: number-game [--factorial] [--sqrt] [--thrt] [--float] NUMBER... TARGET"
    , "Optional operations and decimal inputs are disabled by default."
    ]
