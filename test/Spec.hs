module Main where

import           Control.Monad (unless)
import           Fours
import           System.Exit (exitFailure)

main :: IO ()
main = do
    assert "basic arithmetic works by default"
        (not (null (solveWithOptions defaultOptions [1, 2] 3)))
    assert "factorial is disabled by default"
        (null (solveWithOptions defaultOptions [3] 6))
    assert "square root is disabled by default"
        (null (solveWithOptions defaultOptions [4] 2))
    assert "cube root is disabled by default"
        (null (solveWithOptions defaultOptions [8] 2))
    assert "factorial can be enabled"
        (not (null (solveWithOptions
            (defaultOptions
                { useFactorial = True, useFloatingPoint = True }) [3] 6)))
    assert "square root can be enabled"
        (not (null (solveWithOptions
            (defaultOptions
                { useSqrt = True, useFloatingPoint = True }) [4] 2)))
    assert "cube root can be enabled"
        (not (null (solveWithOptions
            (defaultOptions
                { useTqrt = True, useFloatingPoint = True }) [8] 2)))
    assert "floating-point tolerance is opt-in"
        (null (solveWithOptions defaultOptions [1, 2] 3.000001) &&
         not (null (solveWithOptions
            (defaultOptions { useFloatingPoint = True }) [1, 2] 3.000001)))
  where
    assert description condition = unless condition $ do
        putStrLn ("FAIL: " ++ description)
        exitFailure
