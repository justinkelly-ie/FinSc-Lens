module FinScLens.Horizons

import Control.App
import FinScBox.BoxInt
import FinScBox.Interfaces
import FinScBox.Box
import FinScBox.HereditaryMSet
import FinScBox.Views
import FinScBox.QuadraticExchange
import FinScBox.MultisetCodec
import FinScBox.BlackRedZoom
import FinScSpace

%default total

--------------------------------------------------------------------------------
-- 1. TOPOLOGICAL RELICS, CLOSE OUTCOMES, HORIZON SPECS & BOUNDARY EXCEPTIONS
--------------------------------------------------------------------------------

||| Quenched unsigned `MultisetBit` skeleton observed after `GohBound` exhaustion.
public export
TopologicalRelic : Type
TopologicalRelic = HereditaryMSet MultisetBit

||| Observer classification of a quenched final state after closing an `App1` universe handle.
public export
data CloseOutcome : Type where
  ||| All opposing polarities annihilated back to the 0D vacuum root `[]`.
  CleanVacuumCollapse : CloseOutcome
  ||| System froze at a static relic with exact global signed multiplicity sum and active work.
  FrozenAtHorizon     : (staticTime : Time) -> (canonicalText : String) -> (workSteps : Nat) -> (globalNetSum : BoxInt) -> CloseOutcome

public export
Eq CloseOutcome where
  CleanVacuumCollapse           == CleanVacuumCollapse           = True
  (FrozenAtHorizon t1 s1 w1 n1) == (FrozenAtHorizon t2 s2 w2 n2) =
    t1 == t2 && s1 == s2 && w1 == w2 && n1 == n2
  _ == _ = False

public export
Show CloseOutcome where
  show CleanVacuumCollapse = "CleanVacuumCollapse([])"
  show (FrozenAtHorizon t txt work net) =
    "FrozenAtHorizon(time=" ++ show t ++ ", work=" ++ show work ++ ", net=" ++ show net ++ ", text=" ++ txt ++ ")"

public export
closeNetSum : CloseOutcome -> BoxInt
closeNetSum CleanVacuumCollapse       = 0
closeNetSum (FrozenAtHorizon _ _ _ g) = g

public export
closeOutcomeText : CloseOutcome -> String
closeOutcomeText CleanVacuumCollapse         = "[]"
closeOutcomeText (FrozenAtHorizon _ txt _ _) = txt

||| Counts active streaming peel work on `root : Configuration`:
||| causal load dipoles and throttle dipoles charge ONLY their outer boundary quanta (`1` per pole).
public export
rootActivePeelWork : Configuration -> Nat
rootActivePeelWork (MkHMSet b) =
  let (dipoles, active) = partitionBox (\k => case unpackSignedWrapEntry k of
                                                Just (_, w) => w == MkBoxInt 1 || w == MkBoxInt (-1)
                                                Nothing     => False) b
  in totalL1Box dipoles + fastPeelWorkHMSet (MkHMSet active)

||| Total global signed sum `statePolarityNet st + stateFluxNet st` of an `EvolutionState k`.
public export
stateNetSum : Ord k => EvolutionState k -> BoxInt
stateNetSum st = statePolarityNet st + stateFluxNet st

public export
mkCloseOutcome : (isEmpty : Bool) -> (work : Nat) -> (net : BoxInt) -> (txt : String) -> CloseOutcome
mkCloseOutcome True  _    _   _   = CleanVacuumCollapse
mkCloseOutcome False work net txt = FrozenAtHorizon (StaticTime 0 (cast work)) txt work net

||| Classifies a closed `EvolutionState k` into a `CloseOutcome`.
public export
classifyFlatClose : Ord k => EvolutionState k -> CloseOutcome
classifyFlatClose state =
  let work = stateActiveWork state
  in mkCloseOutcome (state == neutral) work (stateNetSum state) ("FlatSparse(" ++ show work ++ " active)")

||| Classifies a closed hereditary `Configuration` into a `CloseOutcome`.
public export
classifyHereditaryClose : Configuration -> CloseOutcome
classifyHereditaryClose root =
  mkCloseOutcome (isEmptyHMSet root) (rootActivePeelWork root) (sumHMSet root) (renderPureMultiset root)

||| External observation horizon (`Observer = Time` cutoff + UV zoom depth).
public export
record HorizonSpec where
  constructor MkHorizonSpec
  boundTime  : Time
  retroDepth : Nat
  budgetCap  : Nat

public export
Eq HorizonSpec where
  a == b = a.boundTime == b.boundTime && a.retroDepth == b.retroDepth && a.budgetCap == b.budgetCap

public export
Show HorizonSpec where
  show h =
    "HorizonSpec(bound=" ++ show h.boundTime ++
    ", retro=" ++ show h.retroDepth ++
    ", budget=" ++ show h.budgetCap ++ ")"

public export
isBoundedHorizonTime : Time -> Bool
isBoundedHorizonTime t = isValidTime t && t /= OpenFuture && t /= BilateralTime

||| Sterling recognition predicate certifying a bounded, non-inverted `HorizonSpec`.
public export
isValidHorizonSpec : HorizonSpec -> Bool
isValidHorizonSpec h = isBoundedHorizonTime h.boundTime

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

||| Readout returned when probing a live black-box universe through a `HorizonSpec`.
public export
record HorizonObservationReport where
  constructor MkHorizonObservationReport
  horizonTime     : Time
  retroDepth      : Nat
  cyclesCompleted : Nat
  streamWorkUsed  : Nat
  freezeReason    : StreamFreezeReason

public export
Eq HorizonObservationReport where
  a == b =
    a.horizonTime == b.horizonTime &&
    a.retroDepth == b.retroDepth &&
    a.cyclesCompleted == b.cyclesCompleted &&
    a.streamWorkUsed == b.streamWorkUsed &&
    a.freezeReason == b.freezeReason

public export
Show HorizonObservationReport where
  show r =
    "HorizonObservationReport(time=" ++ show r.horizonTime ++
    ", retro=" ++ show r.retroDepth ++
    ", cycles=" ++ show r.cyclesCompleted ++
    ", workUsed=" ++ show r.streamWorkUsed ++
    ", reason=" ++ show r.freezeReason ++ ")"

||| Freezes a constant-work-per-cycle observer stream via `freezeStateStreamWith`.
public export
observeHorizonFreeze : HorizonSpec -> (workPerCycle : Nat) -> HorizonObservationReport
observeHorizonFreeze spec workPerCycle =
  let (relic, _) =
        freezeStateStreamWith
          spec.retroDepth
          (MkGohBound {capacity = spec.budgetCap} spec.budgetCap)
          spec.budgetCap
          (\u => if workPerCycle == 0 then (StreamSkip, 0, 1) else (StreamYield u, workPerCycle, 0))
          ()
  in MkHorizonObservationReport
       spec.boundTime
       spec.retroDepth
       (if workPerCycle == 0 then 0 else relic.stepsConsumed)
       relic.yieldsConsumed
       relic.freezeReason

--------------------------------------------------------------------------------
-- 2. SERIALIZED BOUNDARY VALIDATORS
--------------------------------------------------------------------------------

||| Validates and decodes serialized multiset text in a single pass, returning a certified canonical `Subset`.
export
validateAndDecodeSetting :
  Has [Exception UniverseErr] e =>
  String -> App e (Subset Configuration (\m => isCanonicalHMSet m = True))
validateAndDecodeSetting txt =
  case decodeCanonicalMultiset txt of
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

||| Enforces a bounded `HorizonSpec` (`Rule 01`) via `recognizeBy isValidHorizonSpec` before probing `App1`.
export
requireValidHorizon :
  Has [Exception UniverseErr] e =>
  (spec : HorizonSpec) -> App e (Subset HorizonSpec (\h => isValidHorizonSpec h = True))
requireValidHorizon = requireBy isValidHorizonSpec InvalidHorizonSpecError

--------------------------------------------------------------------------------
-- 3. POLYNUMBER HORIZON CUTOFFS & GOH SPREAD STREAM FREEZE-OUT
--------------------------------------------------------------------------------

||| Derives an observer `HorizonSpec` intrinsically from `selfBoundOfHMSet (spreadZHMSet polyOrder)`.
public export
mkPolyBoundHorizonSpec : (polyOrder, retroDepth : Nat) -> HorizonSpec
mkPolyBoundHorizonSpec polyOrder retroDepth =
  let (_, stepBudget) = selfBoundOfHMSet (spreadZHMSet polyOrder)
  in MkHorizonSpec (BoundedTime stepBudget) retroDepth stepBudget

||| Streams irreducible Cigler-Herbig spread polynomial factors `Psi_d(x)` across ticks `d = 1..n`.
public export
streamGohDivisorFactors : (n : Nat) -> TimeStream OpenFuture Configuration
streamGohDivisorFactors n =
  let tbl = gohPsiBoxUpTo n
  in MkTimeStream 1 (\d =>
       if d == 0 || d > n
         then StreamDone
         else if dividesNatPos d n
           then StreamYield (lookupGohPsi d tbl)
           else StreamSkip)

||| Freezes `streamGohDivisorFactors n` via Cauchy multiplication (`*`) under `selfBoundOfHMSet (spreadZHMSet n)`.
public export
freezeGohSpreadStream : (n : Nat) -> (Configuration, Nat, Nat, Nat, StreamFreezeReason)
freezeGohSpreadStream n =
  let (MkAnyGohBound _ yBound, sBudget) = selfBoundOfHMSet (spreadZHMSet n)
      relic = freezeTimeStreamWith 0 yBound sBudget (*) 1 (streamGohDivisorFactors n)
  in (relic.relicState, yBound.boundSteps, relic.yieldsConsumed, relic.stepsConsumed, relic.freezeReason)

--------------------------------------------------------------------------------
-- 4. COMPILE-TIME QTT 0 CODEC & GOH SPREAD THEOREMS
--------------------------------------------------------------------------------

public export
0 prfVacuumZeroStreamWork :
  (FinScBox.Views.streamPeelWorkHMSet (the Configuration FinScBox.HereditaryMSet.emptyHMSet)).workSteps = 0
prfVacuumZeroStreamWork = Refl

public export
0 prfQuenchRelicIdempotent :
  (let r0 : TopologicalRelic
       r0 = FinScBox.HereditaryMSet.castSupportHMSet FinScBox.BlackRedZoom.sampleUnitPairMSet
       c0 : Configuration
       c0 = FinScBox.HereditaryMSet.castSupportHMSet r0
   in the TopologicalRelic (FinScBox.HereditaryMSet.castSupportHMSet c0) == r0) = True
prfQuenchRelicIdempotent = Refl

public export
0 prfLoadThrottleLocalizedRoundTrips :
  (let pos = mkPureCoord [-8, 7, -3]
       kL  = mkSignedWrapKey 1 FinScBox.BlackRedZoom.sampleUnitPairMSet
       kT  = mkSignedWrapKey (-1) FinScBox.BlackRedZoom.sampleUnitPairMSet
       kM  = mkLocalizedKey pos FinScBox.BlackRedZoom.sampleUnitPairMSet
   in (unpackSignedWrapKey 1 kL == Just FinScBox.BlackRedZoom.sampleUnitPairMSet) &&
      (unpackSignedWrapKey (-1) kT == Just FinScBox.BlackRedZoom.sampleUnitPairMSet) &&
      (lookupLocalizedAt pos (wrapBox kM) == FinScBox.BlackRedZoom.sampleUnitPairMSet)) = True
prfLoadThrottleLocalizedRoundTrips = Refl

public export
0 prfPythPowerMatchesSpreadZ28 :
  (let MkQuadraticTriple _ b1 r1 = FinScBox.QuadraticExchange.pythPowerTriple 1 (MkBoxInt 28)
       MkQuadraticTriple _ b2 _  = FinScBox.QuadraticExchange.pythPowerTriple 2 (MkBoxInt 28)
       MkQuadraticTriple _ b3 _  = FinScBox.QuadraticExchange.pythPowerTriple 3 (MkBoxInt 28)
       MkQuadraticTriple _ b4 _  = FinScBox.QuadraticExchange.pythPowerTriple 4 (MkBoxInt 28)
       num                       = 4 * b1 * b1
       den                       = r1 * r1
   in (evalHomogPolyHMSet 1 (spreadZHMSet 1) num den == 4 * b1 * b1) &&
      (evalHomogPolyHMSet 2 (spreadZHMSet 2) num den == 4 * b2 * b2) &&
      (evalHomogPolyHMSet 3 (spreadZHMSet 3) num den == 4 * b3 * b3) &&
      (evalHomogPolyHMSet 4 (spreadZHMSet 4) num den == 4 * b4 * b4)) = True
prfPythPowerMatchesSpreadZ28 = Refl
