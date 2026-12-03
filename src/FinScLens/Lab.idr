module FinScLens.Lab

import Control.App
import FinScBox.BoxInt
import FinScBox.Interfaces
import FinScBox.Box
import FinScBox.HereditaryMSet
import FinScBox.Lenses
import FinScBox.BlackRedZoom
import FinScSpace
import FinScLens.Horizons
import FinScLens.Measurements

%default total

--------------------------------------------------------------------------------
-- POLYMORPHIC `BlackBoxLab` HARNESS OVER `Space n` & HEREDITARY UNIVERSES
--------------------------------------------------------------------------------

public export
record StepTel where
  constructor MkStepTel
  stQuad  : BoxInt
  stWork  : Nat
  stBalOk : Bool

public export
Eq StepTel where
  a == b = a.stQuad == b.stQuad && a.stWork == b.stWork && a.stBalOk == b.stBalOk

public export
Show StepTel where
  show t = "StepTel(Q=" ++ show t.stQuad ++ ", work=" ++ show t.stWork ++ ", balOk=" ++ show t.stBalOk ++ ")"

public export
isValidStepTel : StepTel -> Bool
isValidStepTel t = t.stQuad >= 0 && t.stBalOk

public export
record EndAudit (k : Type) where
  constructor MkEndAudit
  eaState  : EvolutionState k
  eaQuad   : BoxInt
  eaAntiOk : Bool
  eaSymOk  : Bool
  eaBalOk  : Bool
  eaNetSum : BoxInt

public export
Ord k => Eq (EndAudit k) where
  a == b =
    a.eaState == b.eaState &&
    a.eaQuad == b.eaQuad &&
    a.eaAntiOk == b.eaAntiOk &&
    a.eaSymOk == b.eaSymOk &&
    a.eaBalOk == b.eaBalOk &&
    a.eaNetSum == b.eaNetSum

public export
Show k => Show (EndAudit k) where
  show a =
    "EndAudit(Q=" ++ show a.eaQuad ++
    ", antiOk=" ++ show a.eaAntiOk ++
    ", symOk=" ++ show a.eaSymOk ++
    ", balOk=" ++ show a.eaBalOk ++
    ", net=" ++ show a.eaNetSum ++ ")"

public export
isValidEndAudit : Ord k => EndAudit k -> Bool
isValidEndAudit a =
  isCanonicalEvolutionState a.eaState &&
  a.eaQuad == stateQuadrance a.eaState &&
  a.eaAntiOk && a.eaSymOk && a.eaBalOk &&
  a.eaNetSum == 0

public export
endAuditFlagsOk : EndAudit k -> Bool
endAuditFlagsOk a = a.eaBalOk && a.eaAntiOk && a.eaSymOk

public export
record BlackBoxLab (e : List Error) (box : Type) (k : Type) where
  constructor MkBlackBoxLab
  labBasis     : AxisBasis k
  labBoot      : App1 e box
  labInject    : EvolutionState k -> (1 u : box) -> App1 e box
  labStepSteps : StepMode -> Nat -> (1 u : box) -> App1 e box
  labObserve   : {0 out : Type} -> (EvolutionState k -> out) -> (1 u : box) -> App1 e (PureObservation u out)
  labStepTel   : (1 u : box) -> App1 e (PureObservation u StepTel)
  labEndAudit  : (1 u : box) -> App1 {u = Any} e (EndAudit k)

export
flatEndAudit : Ord k => (1 u : ClosedBox (AxisBasis k) (EvolutionState k)) -> App1 {u = Any} e (EndAudit k)
flatEndAudit u = App1.do
  st <- closeClosed0D u
  let netW = abs (stateNetSum st)
  App1.pure (MkEndAudit st (stateQuadrance st) (stateFluxAntisym st) (stateLoadSym st) True netW)

export
hereditaryEndAudit : (1 u : ClosedBox () Configuration) -> App1 {u = Any} e (EndAudit PureMultiset)
hereditaryEndAudit u = App1.do
  obsLens <- observeClosedLens
               (zoomedPureLens (blackShift 1) emptyHMSet (zoomSpace (redShift 1)))
               u
  let MkPureObs u1 zoomedBack _ = obsLens
  finRoot <- closeClosed0D u1
  let st     = (unpackRootToEvolutionState finRoot).stateData
      balOk  = verifyRootBalancedDipoles finRoot
      lensOk = zoomedBack == finRoot
      netW   = abs (sumHMSet finRoot)
  App1.pure (MkEndAudit st (stateQuadrance st)
                        (stateFluxAntisym st && lensOk)
                        (stateLoadSym st) balOk netW)

export
flatLab : {n : Nat} -> BlackBoxLab e (ClosedBox (AxisBasis (Space n)) (EvolutionState (Space n))) (Space n)
flatLab =
  MkBlackBoxLab
    spaceBasis
    (bootFlatWith spaceBasis)
    injectFlatState
    (\mode, steps => stepFlatStepsWith steps (canonDynamicsParams mode))
    (\proj, u => observeClosedPure proj u)
    (observeClosedPure (\st => MkStepTel (stateQuadrance st) (stateActiveWork st) True))
    flatEndAudit

export
hereditaryLab : (minDim : Nat) -> BlackBoxLab e (ClosedBox () Configuration) PureMultiset
hereditaryLab minDim =
  MkBlackBoxLab
    (pureMSetBasis minDim)
    bootHereditary0D
    injectHereditaryState
    (\mode, steps => stepHereditaryStepsWith minDim steps (canonDynamicsParams mode))
    (\proj, u => observeClosedPure (\r => proj (unpackRootToEvolutionState r).stateData) u)
    (observeClosedPure (\r => MkStepTel (stateQuadrance (unpackRootToEvolutionState r).stateData)
                                        (rootActivePeelWork r)
                                        (verifyRootBalancedDipoles r)))
    hereditaryEndAudit

export
bootInjectAndStep :
  BlackBoxLab e box k ->
  StepMode ->
  Nat ->
  EvolutionState k ->
  App1 e box
bootInjectAndStep lab mode steps seed = App1.do
  u0 <- lab.labBoot
  u1 <- lab.labInject seed u0
  if steps == 0 then App1.pure1 u1 else lab.labStepSteps mode steps u1

export
runLabFieldSteps :
  BlackBoxLab e box k ->
  StepMode ->
  Nat ->
  (1 u : box) ->
  App1 {u = Any} e (EndAudit k)
runLabFieldSteps lab _    Z     u = lab.labEndAudit u
runLabFieldSteps lab mode steps u = App1.do
  u1 <- lab.labStepSteps mode steps u
  lab.labEndAudit u1

export
bootInjectAndRun :
  BlackBoxLab e box k ->
  StepMode ->
  Nat ->
  EvolutionState k ->
  App1 {u = Any} e (EndAudit k)
bootInjectAndRun lab mode steps seed = App1.do
  u2 <- bootInjectAndStep lab mode steps seed
  lab.labEndAudit u2

export
bootInjectObserveAndClose :
  BlackBoxLab e box k ->
  StepMode ->
  Nat ->
  EvolutionState k ->
  (EvolutionState k -> out) ->
  App1 {u = Any} e (out, EndAudit k)
bootInjectObserveAndClose lab mode steps seed proj = App1.do
  u2  <- bootInjectAndStep lab mode steps seed
  obs <- lab.labObserve proj u2
  let MkPureObs u3 val _ = obs
  ea  <- lab.labEndAudit u3
  App1.pure (val, ea)

export
driveLabStepsTel :
  BlackBoxLab e box k ->
  StepMode ->
  (rem : Nat) ->
  (1 u : box) ->
  (maxQ : BoxInt) ->
  (accWork : Nat) ->
  (balOk : Bool) ->
  App1 {u = Any} e (EndAudit k, BoxInt, Nat, Bool)
driveLabStepsTel lab _ Z u maxQ accWork balOk = App1.do
  ea <- lab.labEndAudit u
  App1.pure (ea, maxQ, accWork, balOk && ea.eaBalOk)
driveLabStepsTel lab mode (S rem) u maxQ accWork balOk = App1.do
  u1  <- lab.labStepSteps mode 1 u
  obs <- lab.labStepTel u1
  let MkPureObs u2 tel _ = obs
  let nextMax = if tel.stQuad > maxQ then tel.stQuad else maxQ
  driveLabStepsTel lab mode rem u2 nextMax (accWork + tel.stWork) (balOk && tel.stBalOk)

export
bootInjectAndRunTel :
  Ord k =>
  BlackBoxLab e box k ->
  StepMode ->
  Nat ->
  EvolutionState k ->
  App1 {u = Any} e (EndAudit k, QuadSummary, Nat, Bool)
bootInjectAndRunTel lab mode steps seed = App1.do
  u0  <- lab.labBoot
  u1  <- lab.labInject seed u0
  obs <- lab.labObserve stateQuadrance u1
  let MkPureObs u2 initQ _ = obs
  (ea, maxQ, work, balOk) <- driveLabStepsTel lab mode steps u2 initQ 0 True
  App1.pure (ea, MkQuadSummary initQ ea.eaQuad maxQ ea.eaNetSum, work, balOk)
