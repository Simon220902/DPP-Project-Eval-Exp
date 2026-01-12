module Main where

import Test.QuickCheck
import Test.QuickCheck.Monadic
import System.Process
import Control.Exception (try, SomeException)
import Futhark.Data (putValue, valueText)
import Data.Text (pack, unpack)

import Model

main :: IO ()
main =
  quickCheckWith stdArgs { maxSuccess = 500 }
    $  within 10000000 prop_cMatchesModel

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
genExpr n =
  oneof
    [ Lit <$> arbitrary
    , Add <$> genExpr (n `div` 2) <*> genExpr (n `div` 2)
    , Mul <$> genExpr (n `div` 2) <*> genExpr (n `div` 2)
    ]

prop_cMatchesModel :: Expr -> Property
prop_cMatchesModel expr =
  monadicIO $ do
    let input = renderExpr expr
    let modelResult =
          case putValue (modelEval expr) of
            Just v -> Right (unpack (valueText v))
            Nothing -> Left "couldn't convert model-value to Futhark value"
    cResult <- run (runC input)

    monitor $
      counterexample
        ("Input: " ++ input
        ++ "\nC: " ++ show cResult
        ++ "\nModel: " ++ show modelResult)

    assert (cResult == modelResult)



runC :: String -> IO (Either String String)
runC input =
  case putValue (pack input) of
    Just v ->
      do
      r <- try (readProcess "./parallel_tree_contraction" ["-e", "parse_and_evaluate"] (unpack (valueText v)))
      case r of
        Left e    -> pure (Left (show (e :: SomeException)))
        Right out -> pure (Right (trim out))
    Nothing -> pure (Left "Couldn't make string to Futhark array")
  

trim :: String -> String
trim = reverse . dropWhile (`elem` " \n\t") . reverse
