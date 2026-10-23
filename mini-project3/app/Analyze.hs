{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.Map as Map
import qualified Data.Set as Set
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
import Ebpf.PostDominanceFrontier (calculateCD, pc)

-- Runs the information flow analysis on an eBPF assembly file and prints, for every label, the
-- instruction there, its pc level, and the registers / stack bytes that are High on entry and exit.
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
              g = cfg prog
              result = solve entry' labels g
              pcAt = pc g (calculateCD g) result
              entryAt l = lookup' l result
              exitAt l = case [t | (from, t, _) <- Set.toList g, from == l] of
                [] -> entryAt l -- exit instruction: nothing changes
                ts -> bigUnion [evaluateTransition (pcAt l) (entryAt l) t | t <- ts]
          mapM_ (printLabel prog pcAt entryAt exitAt) labels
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

-- The entry state is only printed when it differs from the previous label's exit state
-- (after a jump or at a join point), separated by "--"; otherwise they share one print.
printLabel :: Program -> (Label -> SecurityLevel) -> (Label -> State) -> (Label -> State) -> Label -> IO ()
printLabel prog pcAt entryAt exitAt l = do
  if l == 0 then printState (entryAt l)
  else if exitAt (l - 1) /= entryAt l then putStrLn "  --" >> printState (entryAt l)
  else return ()
  printf "%d [pc = %s]: %s\n" l (show (pcAt l)) (T.unpack (display (prog !! l)))
  printState (exitAt l)

printState :: State -> IO ()
printState s = do
  let hiRegs = [i | i <- [0 .. 10], regLevel s (Reg i) == High]
      hiMem = Map.keys (Map.filter (== High) (mem s))
  if null hiRegs && null hiMem then putStrLn "  (all Low)" else return ()
  mapM_ (printf "  r%d = High\n") hiRegs
  if null hiMem then return () else printf "  stack[%s] = High\n" (intercalate "," (ranges hiMem))

-- [1,2,3,7] -> ["1..3","7"]
ranges :: [Int] -> [String]
ranges [] = []
ranges (x : xs) = (if y == x then show x else show x ++ ".." ++ show y) : ranges rest
  where
    run = takeWhile id (zipWith (==) xs [x + 1 ..])
    y = x + length run
    rest = drop (length run) xs
