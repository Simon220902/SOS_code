{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.Map as Map
import qualified Data.Text as T
import qualified System.Environment as Sys
import System.Exit (exitFailure)
import Text.Printf (printf)

import Data.Text.Display (display)

import Ebpf.Asm
import Ebpf.AsmParser (parseFromFile)
import Ebpf.Display ()
import Ebpf.Cfg (cfg, Label)
import Ebpf.FixpointSolver

-- Runs the interval analysis on an eBPF assembly file and prints, for every label, the
-- instruction there and the register intervals the fixpoint solver settled on entering it.
main :: IO ()
main = do
  args <- Sys.getArgs
  case args of
    [ebpfFile] -> do
      res <- parseFromFile ebpfFile
      case res of
        Left err -> do
          putStrLn "Some sort of error occurred while parsing:"
          print err
          exitFailure
        Right prog -> do
          let labels = [0 .. length prog - 1]
              result = solve labels (cfg prog)
          mapM_ (printLabel prog result) labels
    _ -> putStrLn "Usage: cabal run mini-project1 -- <EBPF_FILE>"

printLabel :: Program -> Map.Map Label State -> Label -> IO ()
printLabel prog result l = do
  printf "%d: %s\n" l (T.unpack (display (prog !! l)))
  case Map.lookup l result of
    Nothing -> undefined
    Just s  ->
      mapM_ (\(i, v) -> printf "  r%d = %s\n" i (showInterval v)) $ filter (not . isBottom . snd) [(i, regInterval s (Reg i)) | i <- [0 .. 10]]

isBottom :: Interval64 -> Bool
isBottom Bottom = True
isBottom _      = False

isTop :: Interval64 -> Bool
isTop (Interval lo hi) = lo == minBound && hi == maxBound
isTop Bottom            = False

showInterval :: Interval64 -> String
showInterval Bottom = "Bottom"
showInterval i@(Interval lo hi)
  | lo == hi  = show lo
  | isTop i   = "⊤"
  | otherwise = "[" ++ show lo ++ ", " ++ show hi ++ "]"
