module Fours
    ( Options(..)
    , defaultOptions
    , solveWithOptions
    ) where

import Control.Applicative
import Control.Monad
import Data.List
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

instance Show Expr where
    show (Val x) = show x
    show (Fac x) = show x ++ "!"
    show (Sqrt x) = show x ++ "SR"
    show (Tqrt x) = show x ++ "CR"
    show t@(Tree o l r) = case o of
        Multiply -> "(" ++ show l ++ "*" ++ show r ++ ")"
        Add -> "(" ++ show l ++ "+" ++ show r ++ ")"
        Subtract -> "(" ++ show l ++ "-" ++ show r ++ ")"
        Divide -> "(" ++ show l ++ "/" ++ show r ++ ")"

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

isAnswer :: Float -> Maybe Float -> Bool
isAnswer _ Nothing = False
isAnswer y (Just x) = x == y

isAnswerWithOptions :: Options -> Float -> Maybe Float -> Bool
isAnswerWithOptions options
    | useFloatingPoint options = \target result ->
        maybe False
            (\value -> not (isNaN value || isInfinite value) &&
                abs (value - target) <= 1e-6 * max 1 (abs target))
            result
    | otherwise = isAnswer

solveWithOptions :: Options -> [Float] -> Float -> [String]
solveWithOptions options numbers target =
    [ show expression ++ "=" ++ show value
    | expression <- trees options numbers
    , Just value <- [evalExpr expression]
    , isAnswerWithOptions options target (Just value)
    ]
