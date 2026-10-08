-- | sfi-rewrite: your inline reference monitor for micro-eBPF.
--
-- usage: sfi-rewrite IN.asm OUT.asm
--
-- As handed out, this is the identity transformation.  It satisfies
-- requirements (0) and (1), but not (2); try
--
-- >  cabal run sfi-rewrite -- examples/wild_pointer.asm out.asm
-- >  cabal run sfi-kit -- test examples/wild_pointer.asm out.asm
--
-- The skeleton shows one way to structure a rewriter: put the program in
-- labeled form (a label in front of every original ins½truction, symbolic
-- targets for the jumps that stay inside the code region), insert code,
-- and let 'assemble' recompute every jump offset.  Jumps to addresses
-- outside the code region keep their numeric offsets in labeled form: you
-- have to decide what becomes of them.  Nothing obliges you to keep this
-- structure.
module Main (main) where

import qualified Data.Set as S
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Analysis
import Ebpf.Asm
import MicroEbpf.Layout
import MicroEbpf.Syntax
import MicroEbpf.WellFormed

-- | Labels of the rewritten program: the address of an original
-- instruction, or a label of your own (extend as needed).
data L
  = Orig Int
  | ErrorStub
  deriving (Eq, Ord, Show)

data DGuardType
  = Conditional
  | Bitmask
  | InPlaceSandboxing

data ValueAnalysisType
  = None
  | ValueAnalysis
  | GuardZoneValueAnalysis

rewrite :: DGuardType -> ValueAnalysisType -> Program -> Either String Program
rewrite guardType valueAnalysisType p =
  assemble (
       [ Ins $ Binary B32 Mov regDB $ R $ Reg 1]
       --, Ins $ Binary B32 Mov regSize $ R $ Reg 2] -- it doesn't look like this is getting used for anything
    ++ case guardType of
        Conditional -> []
        Bitmask ->
          [Ins $ Binary B32 Mov regMask $ R $ Reg 2
          , Ins $ Binary B32 Sub regMask $ Imm 1]
        InPlaceSandboxing -> []
    ++ withAddresses (map relabel (labeled p))
    ++ [Label ErrorStub
        , Ins Error ]
  )
  
  where
    -- TODO: a prologue; a check in front of every load and store that is
    -- not safe by construction; a stub that ends the run with error; a
    -- treatment of the jumps whose target lies outside the code region.
    
    -- These registers should never be overwritten
    regDL      = Reg 10
    regDB      = Reg 11
    regMask    = Reg 12
    -- These register can be overwritten
    regScratch = Reg 13
    
    safe :: S.Set Int
    safe = case valueAnalysisType of
      None -> S.empty
      ValueAnalysis -> safeAccesses p
      GuardZoneValueAnalysis -> safeAccessesGuardZone p
    
    -- 'labeled' puts exactly one item after every label, so the label in
    -- front of an item is the code address of its original instruction.
    withAddresses (Label (Orig a) : it : rest) =
      Label (Orig a) : transform a it ++ withAddresses rest
    withAddresses (it : rest) = it : withAddresses rest
    withAddresses [] = []

    conditionalDataGuard :: Reg -> Maybe Offset -> [Item L]
    conditionalDataGuard reg maybeOffset = 
      code
      -- if rsrc < DB goto error
      ++ [JCondTo Jlt checkReg (R regDB) ErrorStub]
      -- if rsrc >= DL goto error
      ++ [JCondTo Jge checkReg (R regDL) ErrorStub]
      where
        (checkReg, code) =
          case maybeOffset of
            Just imm ->
              (
                regScratch,
                [ Ins (Binary B32 Mov regScratch (R reg))
                , Ins (Binary B32 Add regScratch (Imm imm))]
              )
            Nothing -> (reg, [])
    
    -- Assumes: size = 2^m and db = k*2^m (this needs to be enforced by the runtime)
    -- Furthermore programs that resulted in a violation, might not terminate anymore (see examples/scan_zero.asm)
    bitmaskDataGuard :: Reg -> Maybe Offset -> [Item L]
    bitmaskDataGuard reg maybeOffset =
      addrInScratchRegCode
      ++ [ Ins $ Binary B32 And regScratch $ R $ regMask
         , Ins $ Binary B32 Or regScratch $ R $ regDB]
      where
        addrInScratchRegCode =
          case maybeOffset of
            Just imm ->
              [ Ins (Binary B32 Mov regScratch (R reg))
              , Ins (Binary B32 Add regScratch (Imm imm))]
            Nothing ->
              [ Ins (Binary B32 Mov regScratch (R reg))]
    
    inPlaceDataguard :: Reg -> Maybe Offset -> [Item L]
    inPlaceDataguard (Reg 10) _ = [] -- R10 + offset is always at least within the guard zones
    inPlaceDataguard reg maybeOffset = conditionalDataGuard reg maybeOffset -- just hard coded to baseline dGuard for simplicity

    dGuard :: Reg -> Maybe Offset -> [Item L]
    dGuard = case guardType of
      Conditional -> conditionalDataGuard
      Bitmask -> bitmaskDataGuard
      InPlaceSandboxing -> inPlaceDataguard
    
    addressReg :: Reg -> Reg
    addressReg = case guardType of
      Conditional -> id
      Bitmask -> const regScratch
      InPlaceSandboxing -> id
    
    withOffset :: Maybe Offset -> Maybe Offset
    withOffset = case guardType of
      Conditional -> id
      Bitmask -> const Nothing
      InPlaceSandboxing -> id
    
    transform :: Int -> Item L -> [Item L]
    transform a it@(Ins _) | a `S.member` safe = [it]
    transform _ (Ins (Load B32 rdst rsrc maybeOffset)) =
      dGuard rsrc maybeOffset
      ++ [Ins (Load B32 rdst (addressReg rsrc) (withOffset maybeOffset))]
    transform _ (Ins (Store B32 rdst maybeOffset (R rsrc))) =
      dGuard rdst maybeOffset
      ++ [Ins (Store B32 (addressReg rdst) (withOffset maybeOffset) (R rsrc))]
    transform _ (Ins (Jmp _)) = [JmpTo ErrorStub]
    transform _ (Ins (JCond cmp reg regimm _)) = [JCondTo cmp reg regimm ErrorStub]
    transform _ it = [it]

relabel :: Item Int -> Item L
relabel it =
  case it of
    Label s -> Label (Orig s)
    Ins i -> Ins i
    JmpTo s -> JmpTo (Orig s)
    JCondTo c r ri s -> JCondTo c r ri (Orig s)

parseDGuard :: String -> DGuardType
parseDGuard "bitmask"     = Bitmask
parseDGuard "in-place"    = InPlaceSandboxing
parseDGuard _             = Conditional

parseVA :: String -> ValueAnalysisType
parseVA "va"        = ValueAnalysis
parseVA "guardzone" = GuardZoneValueAnalysis
parseVA _           = None

main :: IO ()
main = do
  args <- getArgs
  case args of
    [gStr, vaStr, fin, fout] -> do
      let g  = parseDGuard gStr
      let va = parseVA vaStr
      parsed <- parseProgramFile fin
      p <- either failWith return parsed
      either (\e -> failWith ("input is not well-formed: " ++ e)) return (wellFormed Input p)
      p' <- either failWith return (rewrite g va p)
      either (\e -> failWith ("BUG: output is not well-formed: " ++ e)) return (wellFormed Output p')
      writeFile fout (showProgram p')
    _ -> failWith "usage: sfi-rewrite (conditional|bitmask|in-place) (none|va|guardzone) IN.asm OUT.asm"

failWith :: String -> IO a
failWith msg = do
  hPutStrLn stderr msg
  exitFailure
