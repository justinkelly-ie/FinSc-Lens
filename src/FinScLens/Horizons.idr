module FinScLens.Horizons

import Control.App
import FinScBox
import FinScSpaceTime
import FinScLens.Lenses

%default total

--------------------------------------------------------------------------------
-- 1. SUPPORT RESIDUES, CLOSE SUMMARIES, HORIZON SPECS & BOUNDARY EXCEPTIONS
--------------------------------------------------------------------------------

||| Quenched unsigned `MultisetBit` skeleton observed after `GohBound` exhaustion.
public export
SupportResidue : Type
SupportResidue = RecBox MultisetBit

||| Observer close-out summary `(staticTime, workSteps, globalNetSum, residueRoot)`
||| after closing an `App1` universe handle (rendering text lazily on demand).
public export
CloseSummary : Type
CloseSummary = (Time, Nat, BoxInt, Configuration)

public export
isCleanVacuumClose : CloseSummary -> Bool
isCleanVacuumClose (_, _, _, root) = isEmptyRecBox root

public export
closeNetSum : CloseSummary -> BoxInt
closeNetSum (_, _, net, _) = net

public export
closeOutcomeText : CloseSummary -> String
closeOutcomeText (_, _, _, root) = renderRecBox root

||| Classifies a closed Universe `Configuration` into a `CloseSummary`.
public export
classifyUniverseClose : Configuration -> CloseSummary
classifyUniverseClose root =
  let work = if isEmptyRecBox root then 0 else rootActivePeelWork root
  in (StaticTime 0 (cast work), work, totalMassRecBox root, root)

||| External observation horizon `(boundTime, retroDepth, budgetCap)` (`Observer = Time` cutoff + UV zoom depth).
public export
HorizonSpec : Type
HorizonSpec = (Time, Nat, Nat)

public export
hsBoundTime : HorizonSpec -> Time
hsBoundTime (bt, _, _) = bt

public export
hsRetroDepth : HorizonSpec -> Nat
hsRetroDepth (_, rd, _) = rd

public export
hsBudgetCap : HorizonSpec -> Nat
hsBudgetCap (_, _, cap) = cap

||| Sterling recognition predicate certifying a bounded, non-inverted `HorizonSpec`.
public export
isValidHorizonSpec : HorizonSpec -> Bool
isValidHorizonSpec (bt, _, _) =
  isValidTime bt && bt /= OpenFuture && bt /= BilateralTime

||| Typed boundary exceptions raised in the outer `App` observer shell (`MayThrow`)
||| while the inner `App1` universe remains strictly blind and `NoThrow` (`Usage = One`).
public export
data UniverseErr : Type where
  InvalidMultisetTextError   : (input : String) -> UniverseErr
  UnbalancedVacuumSplitError : (netResidual : BoxInt) -> UniverseErr
  HorizonFrozenError         : (horizonTime : Time) -> (reason : StreamFreezeReason) -> (cycles : Nat) -> UniverseErr
  InvalidHorizonSpecError    : (spec : HorizonSpec) -> UniverseErr

public export
Eq UniverseErr where
  (InvalidMultisetTextError a)   == (InvalidMultisetTextError b)   = a == b
  (UnbalancedVacuumSplitError a) == (UnbalancedVacuumSplitError b) = a == b
  (HorizonFrozenError t1 r1 c1)  == (HorizonFrozenError t2 r2 c2)  = t1 == t2 && r1 == r2 && c1 == c2
  (InvalidHorizonSpecError a)    == (InvalidHorizonSpecError b)    = a == b
  _ == _ = False

public export
Show UniverseErr where
  show (InvalidMultisetTextError txt) =
    "InvalidMultisetTextError(" ++ txt ++ ")"
  show (UnbalancedVacuumSplitError net) =
    "UnbalancedVacuumSplitError(net=" ++ show net ++ " /= 0)"
  show (HorizonFrozenError t r cyc) =
    "HorizonFrozenError(time=" ++ show t ++ ", reason=" ++ show r ++ ", cycles=" ++ show cyc ++ ")"
  show (InvalidHorizonSpecError spec) =
    "InvalidHorizonSpecError(" ++ show spec ++ ")"

||| Readout `(horizonTime, retroDepth, cyclesCompleted, streamWorkUsed, freezeReason)` returned when probing a `HorizonSpec`.
public export
HorizonObservationReport : Type
HorizonObservationReport = (Time, Nat, Nat, Nat, StreamFreezeReason)

||| Freezes a constant-work-per-cycle observer stream via `freezeStateStreamWith`.
public export
observeHorizonFreeze : HorizonSpec -> (workPerCycle : Nat) -> HorizonObservationReport
observeHorizonFreeze (bTime, rDepth, cap) workPerCycle =
  let res : SolidifiedStream ()
      res =
        freezeStateStreamWith
          cap
          cap
          (\u => if workPerCycle == 0 then (StreamSkip, 0, 1) else (StreamYield u, workPerCycle, 0))
          ()
  in ( bTime
     , rDepth
     , if workPerCycle == 0 then 0 else ssStepsUsed res
     , ssYieldsUsed res
     , res.freezeReason )

--------------------------------------------------------------------------------
-- 2. SERIALIZED BOUNDARY VALIDATORS
--------------------------------------------------------------------------------

||| Validates and decodes serialized multiset text in a single pass, returning a certified canonical `Subset`.
export
validateAndDecodeSetting :
  Has [Exception UniverseErr] e =>
  String -> App e (Subset Configuration (\m => isCanonicalRecBox m = True))
validateAndDecodeSetting txt =
  case decodeCanonicalRecBox txt of
    Just sub => pure sub
    Nothing  => throw (InvalidMultisetTextError txt)

||| Recognition predicate for 0D zero-sum vacuum splits (`wA + wB == 0`).
public export
isBalancedSplit : (BoxInt, BoxInt) -> Bool
isBalancedSplit (wA, wB) = wA + wB == 0

||| Shared boundary validator lifting any `Bool` recognizer into `App e (Subset a ...)`, throwing `mkErr x` on `No`.
public export
requireBy :
  Has [Exception err] e =>
  (pred : a -> Bool) ->
  (a -> err) ->
  (x : a) ->
  App e (Subset a (\v => pred v = True))
requireBy pred mkErr x =
  case recognizeBy pred x of
    Yes prf => pure (Element x prf)
    No _    => throw (mkErr x)

||| Enforces global 0D zero-sum neutrality (`wA + wB == 0`) via `recognizeBy isBalancedSplit`.
export
requireBalancedSplit :
  Has [Exception UniverseErr] e =>
  (wA, wB : BoxInt) -> App e (Subset (BoxInt, BoxInt) (\p => isBalancedSplit p = True))
requireBalancedSplit wA wB =
  requireBy isBalancedSplit (\(a, b) => UnbalancedVacuumSplitError (a + b)) (wA, wB)

||| Validates and loads a serialized zoom-located multiset spec, returning `((spaceShift, timeShift), unzoomedPayload, zoomedPayload)`.
export
loadZoomSpec :
  Has [Exception UniverseErr] e =>
  String -> App e ((Configuration, Configuration), Configuration, Configuration)
loadZoomSpec txt =
  maybe (throw (InvalidMultisetTextError txt)) pure (interpretZoomSpec txt)

||| Enforces a bounded `HorizonSpec` (`Rule 01`) via `recognizeBy isValidHorizonSpec` before probing `App1`.
export
requireValidHorizon :
  Has [Exception UniverseErr] e =>
  (spec : HorizonSpec) -> App e (Subset HorizonSpec (\h => isValidHorizonSpec h = True))
requireValidHorizon = requireBy isValidHorizonSpec InvalidHorizonSpecError

--------------------------------------------------------------------------------
-- 3. POLYNUMBER HORIZON CUTOFFS
--------------------------------------------------------------------------------

||| Derives an observer `HorizonSpec` intrinsically from `selfBoundOfRecBox (spreadZ polyOrder)`.
public export
mkPolyBoundHorizonSpec : (polyOrder, retroDepth : Nat) -> HorizonSpec
mkPolyBoundHorizonSpec polyOrder retroDepth =
  let (_, stepBudget) = selfBoundOfRecBox (spreadZ polyOrder)
  in (BoundedTime stepBudget, retroDepth, stepBudget)

||| Streams irreducible spread polynumber divisor factors `Psi_d(x)` across ticks `d = 1..n`.
||| (Historically: Goh / Cigler-Herbig cyclotomic spread polynomial factorization.)
public export
streamGohDivisorFactors : (n : Nat) -> Stream OpenFuture PolyNumber
streamGohDivisorFactors n = streamNatBox n (gohDivisorBox n)

||| Freezes `streamGohDivisorFactors n` via Cauchy multiplication (`*`) under `selfBoundOfRecBox (spreadZ n)`.
public export
freezeGohSpreadStream : (n : Nat) -> (PolyNumber, Nat, Nat, Nat, StreamFreezeReason)
freezeGohSpreadStream n =
  let (yBound, sBudget) = selfBoundOfRecBox (spreadZ n)
      res = freezeStreamWith yBound sBudget (*) 1 (streamGohDivisorFactors n)
  in (res.residueState, yBound, ssYieldsUsed res, ssStepsUsed res, res.freezeReason)

--------------------------------------------------------------------------------
-- 4. COMPILE-TIME QTT 0 CODEC & RESIDUE THEOREMS
--------------------------------------------------------------------------------

public export
0 prfVacuumZeroStreamWork :
  FinScBox.Views.swWorkSteps (FinScBox.Views.streamPeelWorkRecBox (the Configuration FinScBox.RecBox.emptyRecBox)) = 0
prfVacuumZeroStreamWork = Refl

public export
0 prfQuenchResidueIdempotent :
  (let r0 : SupportResidue
       r0 = FinScBox.RecBox.castSupportRecBox FinScBox.RecBox.sampleUnitPairRecBox
       c0 : Configuration
       c0 = FinScBox.RecBox.castSupportRecBox r0
   in the SupportResidue (FinScBox.RecBox.castSupportRecBox c0) == r0) = True
prfQuenchResidueIdempotent = Refl
