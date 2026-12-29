module FinScLens.Lab

import Control.App
import FinScBox
import FinScSpaceTime
import FinScLens.Lenses
import FinScLens.Horizons
import FinScLens.Measurements

%default total

--------------------------------------------------------------------------------
-- LINEAR `App1` UNIVERSE LAB RUNNERS & AUDIT SUMMARY
--------------------------------------------------------------------------------

public export
StepTel : Type
StepTel = (BoxInt, Nat, Bool)

public export
isValidStepTel : StepTel -> Bool
isValidStepTel (stQuad, _, stBalOk) = stQuad >= 0 && stBalOk

public export
EndAudit : Type
EndAudit = (EvolutionState, BoxInt, Bool, BoxInt)

public export
eaState : EndAudit -> EvolutionState
eaState (st, _, _, _) = st

public export
eaMatterQuad : EndAudit -> BoxInt
eaMatterQuad (_, mq, _, _) = mq

public export
eaBalOk : EndAudit -> Bool
eaBalOk (_, _, bal, _) = bal

public export
eaNetSum : EndAudit -> BoxInt
eaNetSum (_, _, _, net) = net

public export
eaFieldQuad : EndAudit -> BoxInt
eaFieldQuad = stateQuadrance . eaState

public export
eaQuad : EndAudit -> BoxInt
eaQuad a = eaFieldQuad a + eaMatterQuad a

public export
eaAntiOk, eaSymOk, endAuditFlagsOk, isValidEndAudit : EndAudit -> Bool
eaAntiOk          = stateFluxAntisym . eaState
eaSymOk           = stateLoadSym . eaState
endAuditFlagsOk a = eaBalOk a && eaAntiOk a && eaSymOk a
isValidEndAudit a =
  isCanonicalEvolutionState (eaState a) &&
  eaMatterQuad a >= 0 &&
  endAuditFlagsOk a &&
  eaNetSum a == 0

export
universeEndAudit : (1 u : Universe) -> App1 {u = Any} e EndAudit
universeEndAudit u = App1.do
  finRoot <- closeClosed0D u
  let st = rootEvolutionState finRoot
  App1.pure (st, stateMatterQuadrance st, verifyRootBalancedDipoles finRoot, abs (totalMassRecBox finRoot))

export
bootInjectAndStep : (minDim, steps : Nat) -> EvolutionState -> App1 e Universe
bootInjectAndStep minDim steps seed = App1.do
  u0 <- bootUniverse
  u1 <- injectUniverseState seed u0
  if steps == 0 then App1.pure1 u1 else stepUniverseSteps minDim steps u1

export
bootInjectAndRun : (minDim, steps : Nat) -> EvolutionState -> App1 {u = Any} e EndAudit
bootInjectAndRun minDim steps seed = App1.do
  u2 <- bootInjectAndStep minDim steps seed
  universeEndAudit u2

export
bootInjectObserveAndClose :
  (minDim, steps : Nat) ->
  EvolutionState ->
  (EvolutionState -> out) ->
  App1 {u = Any} e (out, EndAudit)
bootInjectObserveAndClose minDim steps seed proj = App1.do
  u2  <- bootInjectAndStep minDim steps seed
  obs <- observeClosedPure (\r => proj (rootEvolutionState r)) u2
  let MkPureObs u3 val _ = obs
  ea  <- universeEndAudit u3
  App1.pure (val, ea)

export
bootInjectAndRunTel :
  (minDim, steps : Nat) ->
  EvolutionState ->
  App1 {u = Any} e (EndAudit, QuadSummary, Nat, Bool)
bootInjectAndRunTel minDim steps seed = App1.do
  u1  <- bootInjectAndStep minDim 0 seed
  obs <- observeClosedPure (stepUniverseStepsTelRoot minDim steps) u1
  let MkPureObs u2 (rF, initQ, maxQ, work) _ = obs
  _   <- closeClosed0D u2
  let stF = rootEvolutionState rF
      ea  : EndAudit
      ea  = (stF, stateMatterQuadrance stF, verifyRootBalancedDipoles rF, abs (totalMassRecBox rF))
  App1.pure (ea, mkQuadSummary initQ (eaQuad ea) maxQ (eaNetSum ea), work, eaBalOk ea)

||| Parameter-free `0D` self-bounded epoch lab run (`bootUniverse -> splitVacuum0D amp -> stepUniverseEpoch0D -> universeEndAudit`)
||| requiring zero external `steps : Nat` counter.
export
runUniverseEpoch0D : (amp : BoxInt) -> App1 {u = Any} e EndAudit
runUniverseEpoch0D amp = App1.do
  u0 <- bootUniverse
  u1 <- splitVacuum0D amp u0
  u2 <- stepUniverseEpoch0D u1
  universeEndAudit u2
