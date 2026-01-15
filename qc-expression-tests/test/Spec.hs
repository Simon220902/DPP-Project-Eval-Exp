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

prop_cMatchesModel2 :: Expr2 -> Property
prop_cMatchesModel2 expr =
  monadicIO $ do
    let input = renderExpr2 expr
    let modelVal = modelEval2 expr
    cResult <- run (runC2 input)
    case cResult of
      Right cFutharkResStr ->
        let validated =
              (cFutharkResStr == "f64.nan" || cFutharkResStr == "f64.inf" || cFutharkResStr == "-f64.inf" || cFutharkResStr == "f32.nan" || cFutharkResStr == "f32.inf" || cFutharkResStr == "-f32.inf")  -- isNaN modelVal || isInfinite modelVal || approxEq (1.0e-12 :: Double) 0.0 modelVal -- (This is a bit of a hack...)
              || case readMaybe (take (length cFutharkResStr - 3) cFutharkResStr) :: Maybe Double of
                     Just cVal ->
                      if approxEq (1.0e-12 :: Double) 0.0 cVal then isNaN modelVal || isInfinite modelVal || approxEq (1.0e-4 :: Double) 0.0 modelVal
                      else if abs cVal < (1.0 :: Double)
                        then approxEq (1.0e-4 :: Double) modelVal cVal
                        else approxEq (1.0e-4 :: Double) (1.0 :: Double) (abs (modelVal / cVal)) -- Since we are only doing 6 digits of precision when printing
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