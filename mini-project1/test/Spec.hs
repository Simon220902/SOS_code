module Main (main) where

import qualified Data.Set as Set
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Ebpf.Asm
import Ebpf.AsmParser (parseFromFile)
import Ebpf.Cfg

-- These only exercise the starter-code plumbing (parsing + CFG
-- construction); the actual interval-analysis tests belong here once
-- that work starts.

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = testGroup "plumbing"
  [ unitTests
  , propertyTests
  ]

unitTests :: TestTree
unitTests = testGroup "unit"
  [ testCase "add.asm parses and yields a non-empty CFG" $ do
      res <- parseFromFile "examples/add.asm"
      case res of
        Left err   -> assertFailure ("parse failed: " ++ show err)
        Right prog -> assertBool "expected at least one CFG edge" (not (Set.null (cfg prog)))
  ]

instance Arbitrary Jcmp where
  arbitrary = elements [Jeq, Jne, Jgt, Jge, Jlt, Jle, Jsgt, Jsge, Jslt, Jsle]

propertyTests :: TestTree
propertyTests = testGroup "property"
  [ testProperty "neg is involutive" $ \c -> neg (neg c) == c
  ]
