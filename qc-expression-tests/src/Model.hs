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
import Test.QuickCheck (Arbitrary(..), Gen, oneof, arbitrary, sized, choose, chooseInt)

data Expr
  = Lit Int32
  | Add Expr Expr
  | Mul Expr Expr
  deriving (Show, Eq)

data Expr2
  = Lit2 Double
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

modelEval2 :: Expr2 -> Double
modelEval2 (Lit2 n)   = n
modelEval2 (Add2 a b) = (modelEval2 a) + (modelEval2 b)
modelEval2 (Mul2 a b) = (modelEval2 a) * (modelEval2 b)
modelEval2 (Div2 a b) = (modelEval2 a) / (modelEval2 b)
  -- let (aVal, bVal) = (modelEval2 a, modelEval2 b) in
  -- if approxEq 1e-12 bVal 0.0 then 0.0 / 0.0
  -- else aVal / bVal
modelEval2 (Sub2 a b) = (modelEval2 a) - (modelEval2 b)

instance Arbitrary Expr where
  arbitrary = sized genExpr
  shrink (Lit n) = Lit <$> shrink n
  shrink (Add a b) =
    [a, b] ++ [Add a' b | a' <- shrink a]
             ++ [Add a b' | b' <- shrink b]
  shrink (Mul a b) =
    [a, b] ++ [Mul a' b | a' <- shrink a]
             ++ [Mul a b' | b' <- shrink b]

genExpr :: Int -> Gen Expr
genExpr 0 = Lit <$> arbitrary
genExpr 1 = Lit <$> arbitrary
genExpr 2 = Lit <$> arbitrary
genExpr n = do
  l <- chooseInt (2, n-1)
  let r = n - l in do
    oneof
      [ Add <$> genExpr (l - 1) <*> genExpr r
      , Mul <$> genExpr (l - 1) <*> genExpr r ]

instance Arbitrary Expr2 where
  arbitrary = sized genExpr2
  shrink (Lit2 n) = Lit2 <$> shrink n
  shrink (Add2 a b) =
    [a, b] ++ [Add2 a' b | a' <- shrink a]
             ++ [Add2 a b' | b' <- shrink b]
  shrink (Mul2 a b) =
    [a, b] ++ [Mul2 a' b | a' <- shrink a]
             ++ [Mul2 a b' | b' <- shrink b]
  shrink (Sub2 a b) =
    [a, b] ++ [Sub2 a' b | a' <- shrink a]
             ++ [Sub2 a b' | b' <- shrink b]
  shrink (Div2 a b) =
    [a, b] ++ [Div2 a' b | a' <- shrink a]
             ++ [Div2 a b' | b' <- shrink b]

genExpr2 :: Int -> Gen Expr2
genExpr2 0 = Lit2 <$> arbitrary
genExpr2 1 = Lit2 <$> arbitrary
genExpr2 2 = Lit2 <$> arbitrary
genExpr2 n = do
  l <- chooseInt (2, n-1)
  let r = n - l in do
    oneof
      [ Add2 <$> genExpr2 (l - 1) <*> genExpr2 r
      , Mul2 <$> genExpr2 (l - 1) <*> genExpr2 r
      , Div2 <$> genExpr2 (l - 1) <*> genExpr2 r
      , Sub2 <$> genExpr2 (l - 1) <*> genExpr2 r
      ]