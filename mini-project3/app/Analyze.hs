{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.Map as Map
import qualified Data.Text as T
import qualified System.Environment as Sys
import System.Exit (exitFailure)
import Text.Printf (printf)
import Text.Read (readMaybe)
import Data.List (intercalate)

import Data.Text.Display (display)

import Ebpf.Asm
import Ebpf.AsmParser (parseFromFile)
import Ebpf.Display ()
import Ebpf.Cfg (cfg, Label)
import Ebpf.FixpointSolver

-- Runs the information flow analysis on an eBPF assembly file and prints, for every label, the
-- instruction there and the registers / stack bytes that are High on entering it.
-- Everything starts Low except the registers and stack bytes listed on the command line.
main :: IO ()
main = do
  args <- Sys.getArgs
  case args of
    (ebpfFile : flags) | Just (hiRegs, hiMem) <- parseFlags flags ([], []) -> do
      res <- parseFromFile ebpfFile
      case res of
        Left err -> do
          putStrLn "Some sort of error occurred while parsing:"
          print err
          exitFailure
        Right prog -> do
          let labels = [0 .. length prog - 1]
              entry = setRegs [(Reg r, High) | r <- hiRegs] emptyState
              entry' = entry { mem = foldr (\i -> Map.insert i High) (mem entry) hiMem }
              result = solve entry' labels (cfg prog)
          mapM_ (printLabel prog result) labels
    _ -> do
      putStrLn "Usage: cabal run mini-project3 -- <EBPF_FILE> [--regs LIST] [--mem LIST]"
      putStrLn "  LIST is comma separated indices or ranges, e.g. --regs 1,2 --mem 0-7,500"
      putStrLn ("  registers 0-10 and stack bytes 0-" ++ show (stackSize - 1) ++ " given are High, the rest Low")
      exitFailure

parseFlags :: [String] -> ([Int], [Int]) -> Maybe ([Int], [Int])
parseFlags [] acc = Just acc
parseFlags ("--regs" : l : rest) (rs, ms) = parseList 10 l >>= \rs' -> parseFlags rest (rs ++ rs', ms)
parseFlags ("--mem" : l : rest) (rs, ms) = parseList (stackSize - 1) l >>= \ms' -> parseFlags rest (rs, ms ++ ms')
parseFlags _ _ = Nothing

-- "1,3-5" -> [1,3,4,5]; Nothing if malformed or outside [0, hi]
parseList :: Int -> String -> Maybe [Int]
parseList hi l = concat <$> mapM item (words (map (\c -> if c == ',' then ' ' else c) l))
  where
    item s = case break (== '-') s of
      (a, [])    -> readMaybe a >>= \x -> range x x
      (a, _ : b) -> do { x <- readMaybe a; y <- readMaybe b; range x y }
    range x y = if 0 <= x && x <= y && y <= hi then Just [x .. y] else Nothing

printLabel :: Program -> Map.Map Label State -> Label -> IO ()
printLabel prog result l = do
  printf "%d: %s\n" l (T.unpack (display (prog !! l)))
  let s = lookup' l result
      hiRegs = [i | i <- [0 .. 10], regLevel s (Reg i) == High]
      hiMem = Map.keys (Map.filter (== High) (mem s))
  mapM_ (printf "  r%d = High\n") hiRegs
  if null hiMem then return () else printf "  stack[%s] = High\n" (intercalate "," (map show hiMem))
