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
            (defaultOptions { useFactorial = True }) [3] 6)))
    assert "square root can be enabled"
        (not (null (solveWithOptions
            (defaultOptions { useSqrt = True }) [4] 2)))
    assert "cube root can be enabled"
        (not (null (solveWithOptions
            (defaultOptions { useTqrt = True }) [-8] (-2))))
    assert "exact division works as an intermediate step"
        (not (null (solveWithOptions defaultOptions [8, 4, 3] 6)))
    assert "fractional intermediates work without floating point"
        (solveWithOptions defaultOptions [6, 1, 5, 7] 21 ==
            ["(6/(1-(5/7)))=21"])
    assert "roots of fractions work when exact"
        ("((9/4)SR*6)=9" `elem`
            solveWithOptions (defaultOptions { useSqrt = True }) [9, 4, 6] 9)
    assert "irrational roots need floating point"
        (not ("(2SR*8SR)=4" `elem`
            solveWithOptions (defaultOptions { useSqrt = True }) [2, 8] 4))
    assert "floating-point output keeps decimals"
        ("(1.0+2.0)=3.0" `elem`
            solveWithOptions (defaultOptions { useFloatingPoint = True }) [1, 2] 3)
    assert "floating-point tolerance is opt-in"
        (null (solveWithOptions defaultOptions [1, 2] 3.000001) &&
         not (null (solveWithOptions
            (defaultOptions { useFloatingPoint = True }) [1, 2] 3.000001)))
  where
    assert description condition = unless condition $ do
        putStrLn ("FAIL: " ++ description)
        exitFailure
