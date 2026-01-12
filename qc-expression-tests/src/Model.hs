module Model
  ( Expr(..)
  , renderExpr
  , modelEval
  ) where

import Data.Int ( Int32 )

data Expr
  = Lit Int32
  | Add Expr Expr
  | Mul Expr Expr
  deriving (Show, Eq)

renderExpr :: Expr -> String
renderExpr (Lit n)   = show n
renderExpr (Add a b) = "(" ++ renderExpr a ++ "+" ++ renderExpr b ++ ")"
renderExpr (Mul a b) = "(" ++ renderExpr a ++ "*" ++ renderExpr b ++ ")"

modelEval :: Expr -> Int32
modelEval (Lit x) = x
modelEval (Add a b) = (modelEval a) + (modelEval b)
modelEval (Mul a b) = (modelEval a) * (modelEval b)