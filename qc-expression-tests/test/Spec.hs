module Main where

import Test.QuickCheck
import Test.QuickCheck.Monadic
import System.Process
import Control.Exception (try, SomeException)
import Futhark.Data (putValue, valueText)
import Data.Text (pack, unpack)
import Text.Read (readMaybe)

import Model

main :: IO ()
main = do
  quickCheckWith stdArgs { maxSuccess = 500 } $ within 10000000 prop_cMatchesModel
  quickCheckWith stdArgs { maxSuccess = 500 } $ within 10000000 prop_cMatchesModel2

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
genExpr2 n =
  oneof
    [ Lit2 <$> arbitrary
    , Add2 <$> genExpr2 (n `div` 2) <*> genExpr2 (n `div` 2)
    , Mul2 <$> genExpr2 (n `div` 2) <*> genExpr2 (n `div` 2)
    , Div2 <$> genExpr2 (n `div` 2) <*> genExpr2 (n `div` 2)
    , Sub2 <$> genExpr2 (n `div` 2) <*> genExpr2 (n `div` 2)
    ]

prop_cMatchesModel2 :: Expr2 -> Property
prop_cMatchesModel2 expr =
  monadicIO $ do
    let input = renderExpr2 expr
    let modelVal = modelEval2 expr
    cResult <- run (runC2 input)
    case cResult of
      Right cFutharkResStr ->
        let validated =
              if cFutharkResStr == "f32.nan" || cFutharkResStr == "f32.inf" then isNaN modelVal || isInfinite modelVal
              else case readMaybe (take (length cFutharkResStr - 3) cFutharkResStr) :: Maybe Float of
                     Just cVal -> approxEq 0.5 modelVal cVal -- Since we are only doing 6 digits of precision when printing
                     Nothing -> False
        in  do
        monitor $
            counterexample
              ("Input: " ++ input
              ++ "\nC: " ++ cFutharkResStr
              ++ "\nModel: " ++ show modelVal)
        assert validated
      Left failStr -> assert False

runC2 :: String -> IO (Either String String)
runC2 input =
  case putValue (pack input) of
    Just v ->
      do
      r <- try (readProcess "./parallel_tree_contraction" ["-e", "parse_and_evaluate2"] (unpack (valueText v)))
      case r of
        Left e    -> pure (Left (show (e :: SomeException)))
        Right out -> pure (Right (trim out))
    Nothing -> pure (Left "Couldn't make string to Futhark array")