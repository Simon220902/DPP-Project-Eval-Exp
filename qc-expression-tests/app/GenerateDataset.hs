module Main where

import System.Environment (getArgs)
import Test.QuickCheck
import Futhark.Data (putValue, valueText)
import Data.Text (pack, unpack)

import Model

generateExprDataset :: Int -> IO ()
generateExprDataset n = do
  expr <- generate (resize n (arbitrary :: Gen Expr))
  case putValue (pack (renderExpr expr)) of
    Just v -> do
      writeFile "expr.txt" (renderExpr expr)
      writeFile "expr_dataset.txt" (unpack (valueText v))
      putStrLn $ "Generated Expr expression of size " ++ show n ++ " to expr_dataset.txt"    
    Nothing -> putStrLn $ "Could not put '" ++ renderExpr expr ++ "' as Futhark data"

generateExpr2Dataset :: Int -> IO ()
generateExpr2Dataset n = do
  expr <- generate (resize n (arbitrary :: Gen Expr2))
  case putValue (pack (renderExpr2 expr)) of
    Just v -> do
      writeFile "expr2.txt" (renderExpr2 expr)
      writeFile "expr2_dataset.txt" (unpack (valueText v))
      putStrLn $ "Generated Expr2 expression of size " ++ show n ++ " to expr2_dataset.txt"    
    Nothing -> putStrLn $ "Could not put '" ++ renderExpr2 expr ++ "' as Futhark data"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["expr", n] ->
      case reads n of
        [(count, "")] -> generateExprDataset count
        _ -> putStrLn "Usage: generate-dataset expr <count>"
    ["expr2", n] ->
      case reads n of
        [(count, "")] -> generateExpr2Dataset count
        _ -> putStrLn "Usage: generate-dataset expr2 <count>"
    ["both", n] ->
      case reads n of
        [(count, "")] -> do
          generateExprDataset count
          generateExpr2Dataset count
        _ -> putStrLn "Usage: generate-dataset both <count>"
    _ -> do
      putStrLn "Usage:"
      putStrLn "  generate-dataset expr <count>   - Generate Expr (Int32) dataset"
      putStrLn "  generate-dataset expr2 <count>  - Generate Expr2 (Double) dataset"
      putStrLn "  generate-dataset both <count>   - Generate both datasets"
