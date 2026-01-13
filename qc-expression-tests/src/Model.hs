module Model
  ( Expr(..)
  , renderExpr
  , modelEval
  , Expr2(..)
  , renderExpr2
  , modelEval2
  , approxEq
  ) where

import Data.Int ( Int32 )
import Text.Printf ( printf )

data Expr
  = Lit Int32
  | Add Expr Expr
  | Mul Expr Expr
  deriving (Show, Eq)

data Expr2
  = Lit2 Float
  | Add2 Expr2 Expr2
  | Mul2 Expr2 Expr2
  | Div2 Expr2 Expr2
  | Sub2 Expr2 Expr2
  deriving (Show, Eq)

renderExpr :: Expr -> String
renderExpr (Lit n)   = show n
renderExpr (Add a b) = "(" ++ renderExpr a ++ " + " ++ renderExpr b ++ ")" -- The spaces are mainly for later, when we have minus to avoid parser confusion with prefix-minus
renderExpr (Mul a b) = "(" ++ renderExpr a ++ " * " ++ renderExpr b ++ ")"

renderExpr2 :: Expr2 -> String
renderExpr2 (Lit2 n)   = printf "%.10f" (n)
renderExpr2 (Add2 a b) = "(" ++ renderExpr2 a ++ " + " ++ renderExpr2 b ++ ")" -- The spaces are mainly for later, when we have minus to avoid parser confusion with prefix-minus
renderExpr2 (Mul2 a b) = "(" ++ renderExpr2 a ++ " * " ++ renderExpr2 b ++ ")"
renderExpr2 (Div2 a b) = "(" ++ renderExpr2 a ++ " / " ++ renderExpr2 b ++ ")"
renderExpr2 (Sub2 a b) = "(" ++ renderExpr2 a ++ " - " ++ renderExpr2 b ++ ")"

modelEval :: Expr -> Int32
modelEval (Lit x) = x
modelEval (Add a b) = (modelEval a) + (modelEval b)
modelEval (Mul a b) = (modelEval a) * (modelEval b)

approxEq :: (Ord a, Floating a) => a -> a -> a -> Bool
approxEq eps x y = abs (x - y) <= eps

modelEval2 :: Expr2 -> Float
modelEval2 (Lit2 n)   = n
modelEval2 (Add2 a b) = (modelEval2 a) + (modelEval2 b)
modelEval2 (Mul2 a b) = (modelEval2 a) * (modelEval2 b)
modelEval2 (Div2 a b) =
  let (aVal, bVal) = (modelEval2 a, modelEval2 b) in
  if approxEq 1e-6 bVal 0.0 then 0.0 / 0.0
  else aVal / bVal
modelEval2 (Sub2 a b) = (modelEval2 a) - (modelEval2 b)