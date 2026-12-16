module Fours
    ( Options(..)
    , defaultOptions
    , solveWithOptions
    ) where

import Control.Applicative
import Control.Monad
import Data.List
import Data.Ratio
import Math.Gamma

data Options = Options
    { useFactorial :: Bool
    , useSqrt :: Bool
    , useTqrt :: Bool
    , useFloatingPoint :: Bool
    }
    deriving (Eq, Show)

defaultOptions :: Options
defaultOptions = Options False False False False

data Op = Multiply | Divide | Add | Subtract
data Expr = Val Float | Fac Expr | Sqrt Expr | Tqrt Expr | Tree Op Expr Expr

evalExpr (Val x) = Just x
evalExpr (Fac x) = gamma <$> ((+1) <$> (evalExpr x))
evalExpr (Sqrt x) = sqrt <$> (evalExpr x)
evalExpr (Tqrt x) = (\value -> signum value * abs value ** (1/3)) <$> (evalExpr x)
evalExpr (Tree o l r) = case o of
    Multiply -> liftM2 (*) left right
    Add -> liftM2 (+) left right
    Subtract -> liftM2 (-) left right
    Divide -> case right of
        (Just 0) -> Nothing
        _ -> liftM2 (/) left right
  where left = evalExpr l
        right = evalExpr r

-- Evaluates without floating point, using exact fractions. Intermediate
-- results may be fractions; roots and factorials succeed only when the
-- result is still exact.
evalExact :: Expr -> Maybe Rational
evalExact (Val x) = Just (toRational x)
evalExact (Fac x) = evalExact x >>= \q -> do
    n <- wholeNumber q
    if n < 0 || n > maxFactorial then Nothing else Just (fromInteger (product [1..n]))
evalExact (Sqrt x) = evalExact x >>= \q ->
    if q < 0 then Nothing else rationalRoot 2 q
evalExact (Tqrt x) = evalExact x >>= \q ->
    (* signum q) <$> rationalRoot 3 (abs q)
evalExact (Tree o l r) = do
    left <- evalExact l
    right <- evalExact r
    case o of
        Multiply -> Just (left * right)
        Add -> Just (left + right)
        Subtract -> Just (left - right)
        Divide -> if right == 0 then Nothing else Just (left / right)

-- 35! overflows Float, so float mode never matches past this either.
maxFactorial :: Integer
maxFactorial = 34

wholeNumber :: Rational -> Maybe Integer
wholeNumber q
    | denominator q == 1 = Just (numerator q)
    | otherwise = Nothing

-- The k-th root of a non-negative fraction, if it is itself a fraction.
rationalRoot :: Integer -> Rational -> Maybe Rational
rationalRoot k q =
    (%) <$> exactRoot k (numerator q) <*> exactRoot k (denominator q)

-- The k-th root of a non-negative n, if it is a whole number.
exactRoot :: Integer -> Integer -> Maybe Integer
exactRoot _ 0 = Just 0
exactRoot k n
    | root ^ k == n = Just root
    | otherwise = Nothing
  where
    root = newton (until (\x -> x ^ k > n) (* 2) 1)
    -- Newton's method from above converges down to floor (n ** (1/k)).
    newton x =
        let y = ((k - 1) * x + n `div` (x ^ (k - 1))) `div` k
        in if y >= x then x else newton y

instance Show Expr where
    show = showExpr show

-- Renders an expression, formatting each number with showNumber.
showExpr :: (Float -> String) -> Expr -> String
showExpr showNumber = go
  where
    go (Val x) = showNumber x
    go (Fac x) = go x ++ "!"
    go (Sqrt x) = go x ++ "SR"
    go (Tqrt x) = go x ++ "CR"
    go (Tree o l r) = case o of
        Multiply -> "(" ++ go l ++ "*" ++ go r ++ ")"
        Add -> "(" ++ go l ++ "+" ++ go r ++ ")"
        Subtract -> "(" ++ go l ++ "-" ++ go r ++ ")"
        Divide -> "(" ++ go l ++ "/" ++ go r ++ ")"

-- Shows whole numbers without a trailing ".0".
showWhole :: Float -> String
showWhole x
    | fromInteger n == x = show n
    | otherwise = show x
  where n = round x :: Integer

splits xs = init . tail $ zip (inits xs) (tails xs)

combos options l r =
    (id : enabledUnaryOps options) <*>
        (Tree <$> [Add, Subtract, Multiply, Divide] <*> [l] <*> [r])

enabledUnaryOps :: Options -> [Expr -> Expr]
enabledUnaryOps options =
    [ Fac | useFactorial options ] ++
    [ Sqrt | useSqrt options ] ++
    [ Tqrt | useTqrt options ]

trees :: Options -> [Float] -> [Expr]
trees _ [] = []
trees options [x] = (id : enabledUnaryOps options) <*> [Val x]
trees options xs = do
    (f, s) <- splits xs
    l <- trees options f
    r <- trees options s
    combos options l r

isCloseTo :: Float -> Float -> Bool
isCloseTo target value =
    not (isNaN value || isInfinite value) &&
        abs (value - target) <= 1e-6 * max 1 (abs target)

solveWithOptions :: Options -> [Float] -> Float -> [String]
solveWithOptions options numbers target
    | useFloatingPoint options =
        [ show expression ++ "=" ++ show value
        | expression <- trees options numbers
        , Just value <- [evalExpr expression]
        , isCloseTo target value
        ]
    | otherwise =
        [ showExpr showWhole expression ++ "=" ++ showWhole target
        | expression <- trees options numbers
        , evalExact expression == Just (toRational target)
        ]
