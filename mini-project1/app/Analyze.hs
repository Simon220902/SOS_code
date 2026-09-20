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
    _ -> putStrLn "Usage: mini-project1-analyze <EBPF_FILE>"

printLabel :: Program -> Map.Map Label State -> Label -> IO ()
printLabel prog result l = do
  printf "%d: %s\n" l (T.unpack (display (prog !! l)))
  case Map.lookup l result of
    Nothing -> putStrLn "  (unreachable)"
    Just s  -> case filter (not . isTop . snd) [(i, regInterval s (Reg i)) | i <- [0 .. 10]] of
      []       -> putStrLn "  (no constrained registers)"
      informative -> mapM_ (\(i, v) -> printf "  r%d = %s\n" i (showInterval v)) informative

-- unconstrained ("could be anything") registers are the common case and carry no information,
-- so they're left out of the default output rather than repeating [minBound,maxBound] 11 times
-- per label.
isTop :: Interval64 -> Bool
isTop (Interval lo hi) = lo == minBound && hi == maxBound
isTop Bottom            = False

showInterval :: Interval64 -> String
showInterval Bottom = "unreachable"
showInterval (Interval lo hi)
  | lo == hi  = show lo
  | otherwise = "[" ++ show lo ++ ", " ++ show hi ++ "]"
