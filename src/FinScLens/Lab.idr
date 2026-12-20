module FinScLens.Lab

import Control.App
import FinScBox
import FinScSpaceTime
import FinScLens.Lenses
import FinScLens.Horizons
import FinScLens.Measurements

%default total

--------------------------------------------------------------------------------
-- POLYMORPHIC `BlackBoxLab` HARNESS OVER `Space n` & HEREDITARY UNIVERSES
--------------------------------------------------------------------------------

public export
StepTel : Type
StepTel = (BoxInt, Nat, Bool)

public export
isValidStepTel : StepTel -> Bool
isValidStepTel (stQuad, _, stBalOk) = stQuad >= 0 && stBalOk

public export
EndAudit : Type -> Type
EndAudit k = (EvolutionState k, Bool, BoxInt)

public export
eaState : EndAudit k -> EvolutionState k
eaState (st, _, _) = st

public export
eaBalOk : EndAudit k -> Bool
eaBalOk (_, bal, _) = bal

public export
eaNetSum : EndAudit k -> BoxInt
eaNetSum (_, _, net) = net

public export
eaQuad : Ord k => EndAudit k -> BoxInt
eaQuad = stateQuadrance . eaState

public export
eaAntiOk, eaSymOk, endAuditFlagsOk, isValidEndAudit : Ord k => EndAudit k -> Bool
eaAntiOk          = stateFluxAntisym . eaState
eaSymOk           = stateLoadSym . eaState
endAuditFlagsOk a = eaBalOk a && eaAntiOk a && eaSymOk a
isValidEndAudit a =
  isCanonicalEvolutionState (eaState a) &&
  endAuditFlagsOk a &&
  eaNetSum a == 0

public export
record BlackBoxLab (e : List Error) (box : Type) (k : Type) where
  constructor MkBlackBoxLab
  labBasis     : AxisBasis k
  labBoot      : App1 e box
  labInject    : EvolutionState k -> (1 u : box) -> App1 e box
  labStepSteps : Nat -> (1 u : box) -> App1 e box
  labObserve   : {0 out : Type} -> (EvolutionState k -> out) -> (1 u : box) -> App1 e (PureObservation u out)
  labStepTel   : (1 u : box) -> App1 e (PureObservation u StepTel)
  labEndAudit  : (1 u : box) -> App1 {u = Any} e (EndAudit k)

export
flatEndAudit : Ord k => (1 u : ClosedBox (AxisBasis k) (EvolutionState k)) -> App1 {u = Any} e (EndAudit k)
flatEndAudit u = App1.do
  st <- closeClosed0D u
  App1.pure (st, True, abs (stateNetSum st))

export
hereditaryEndAudit : (1 u : ClosedBox () Configuration) -> App1 {u = Any} e (EndAudit (RecBox BoxInt))
hereditaryEndAudit u = App1.do
  finRoot <- closeClosed0D u
  App1.pure (rootEvolutionState finRoot, verifyRootBalancedDipoles finRoot, abs (totalMassRecBox finRoot))

export
flatLab : {n : Nat} -> BlackBoxLab e (ClosedBox (AxisBasis (Space n)) (EvolutionState (Space n))) (Space n)
flatLab =
  MkBlackBoxLab
    spaceBasis
    (bootFlatWith spaceBasis)
    injectFlatState
    stepFlatSteps
    (\proj, u => observeClosedPure proj u)
    (observeClosedPure (\st => (stateQuadrance st, stateActiveWork st, True)))
    flatEndAudit

export
hereditaryLab : (minDim : Nat) -> BlackBoxLab e (ClosedBox () Configuration) (RecBox BoxInt)
hereditaryLab minDim =
  MkBlackBoxLab
    (recBoxBasis minDim)
    bootHereditary0D
    (injectHereditaryStateFrom (recBoxBasis minDim))
    (stepHereditarySteps minDim)
    (\proj, u => observeClosedPure (\r => proj (rootEvolutionState r)) u)
    (observeClosedPure (\r => (stateQuadrance (rootEvolutionState r), rootActivePeelWork r, totalMassRecBox r == 0)))
    hereditaryEndAudit

export
bootInjectAndStep :
  BlackBoxLab e box k ->
  Nat ->
  EvolutionState k ->
  App1 e box
bootInjectAndStep lab steps seed = App1.do
  u0 <- lab.labBoot
  u1 <- lab.labInject seed u0
  if steps == 0 then App1.pure1 u1 else lab.labStepSteps steps u1

export
bootInjectAndRun :
  BlackBoxLab e box k ->
  Nat ->
  EvolutionState k ->
  App1 {u = Any} e (EndAudit k)
bootInjectAndRun lab steps seed = App1.do
  u2 <- bootInjectAndStep lab steps seed
  lab.labEndAudit u2

export
bootInjectObserveAndClose :
  BlackBoxLab e box k ->
  Nat ->
  EvolutionState k ->
  (EvolutionState k -> out) ->
  App1 {u = Any} e (out, EndAudit k)
bootInjectObserveAndClose lab steps seed proj = App1.do
  u2  <- bootInjectAndStep lab steps seed
  obs <- lab.labObserve proj u2
  let MkPureObs u3 val _ = obs
  ea  <- lab.labEndAudit u3
  App1.pure (val, ea)

export
driveLabStepsTel :
  BlackBoxLab e box k ->
  (rem : Nat) ->
  (1 u : box) ->
  (maxQ : BoxInt) ->
  (accWork : Nat) ->
  (balOk : Bool) ->
  App1 {u = Any} e (EndAudit k, BoxInt, Nat, Bool)
driveLabStepsTel lab Z u maxQ accWork balOk = App1.do
  ea <- lab.labEndAudit u
  App1.pure (ea, maxQ, accWork, balOk && eaBalOk ea)
driveLabStepsTel lab (S rem) u maxQ accWork balOk = App1.do
  u1  <- lab.labStepSteps 1 u
  obs <- lab.labStepTel u1
  let MkPureObs u2 (stQ, stW, stBal) _ = obs
  let nextMax = if stQ > maxQ then stQ else maxQ
  driveLabStepsTel lab rem u2 nextMax (accWork + stW) (balOk && stBal)

export
bootInjectAndRunTel :
  Ord k =>
  BlackBoxLab e box k ->
  Nat ->
  EvolutionState k ->
  App1 {u = Any} e (EndAudit k, QuadSummary, Nat, Bool)
bootInjectAndRunTel lab steps seed = App1.do
  u1  <- bootInjectAndStep lab 0 seed
  obs <- lab.labObserve stateQuadrance u1
  let MkPureObs u2 initQ _ = obs
  (ea, maxQ, work, balOk) <- driveLabStepsTel lab steps u2 initQ 0 True
  App1.pure (ea, mkQuadSummary initQ (eaQuad ea) maxQ (eaNetSum ea), work, balOk)

||| Parameter-free `0D` self-bounded epoch lab run (`bootHereditary0D -> splitVacuum0D amp -> stepHereditaryEpoch0D -> hereditaryEndAudit`)
||| requiring zero external `steps : Nat` counter.
export
runHereditaryEpoch0D : (amp : BoxInt) -> App1 {u = Any} e (EndAudit Configuration)
runHereditaryEpoch0D amp = App1.do
  u0 <- bootHereditary0D
  u1 <- splitVacuum0D amp u0
  u2 <- stepHereditaryEpoch0D u1
  hereditaryEndAudit u2
