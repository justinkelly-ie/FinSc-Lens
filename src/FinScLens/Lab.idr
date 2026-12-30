module FinScLens.Lab

import Control.App
import FinScBox
import FinScSpaceTime
import FinScLens.Lenses
import FinScLens.Horizons
import FinScLens.Measurements

%default total

--------------------------------------------------------------------------------
-- 1. LINEAR `App1` UNIVERSE LAB RUNNERS & AUDIT SUMMARY
--------------------------------------------------------------------------------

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
eaQuad : EndAudit -> BoxInt
eaQuad = stateTotalQuadrance . eaState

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
  st <- closeClosed0D u
  let net = stateNetSum st
  App1.pure (st, stateMatterQuadrance st, isCanonicalEvolutionState st && net == 0, abs net)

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
  obs <- observeClosedPure proj u2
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
  obs <- observeClosedPure
           (\st0 =>
              let initQ = stateTotalQuadrance st0
              in iterateN steps
                   (\(s, mx, wk) =>
                      let (s1, _) = stepDynamics minDim s
                          q1      = stateTotalQuadrance s1
                      in (s1, max mx q1, wk + stateActiveWork s1))
                   (st0, initQ, 0))
           u1
  let MkPureObs u2 (stF, maxQ, work) _ = obs
  stInit <- closeClosed0D u2
  let initQ = stateTotalQuadrance stInit
      net   = stateNetSum stF
      ea    : EndAudit
      ea    = (stF, stateMatterQuadrance stF, isCanonicalEvolutionState stF && net == 0, abs net)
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

--------------------------------------------------------------------------------
-- 2. OPEN-RESERVOIR & TWO-UNIVERSE SEAM COUPLING LAB DRIVERS
--------------------------------------------------------------------------------

||| Injects any peeled `Configuration` residue key `k` (directed edge `mkEdgeKey a b` or site key `s`)
||| directly into `EvolutionState` with flux weight `amp`.
public export
injectResidueBond : EvolutionState -> Configuration -> BoxInt -> EvolutionState
injectResidueBond u k amp =
  let (posA, posB) =
        case unpackEdgeKey k of
          Just (a, b) => (a, b)
          Nothing     =>
            let s = projectToSiteRecBox k
            in (s, combine s (wrapRecBox (axisAtom 0)))
  in u <+> singletonBox FZ (setMirroredEdge negWeight posA posB amp BoxLeaf)

||| Coupled two-multiset boundary flow under the universal dynamics law:
||| external reservoir `eSrc : Configuration` peels 1 bond quantum (`qAmp`, quadrance `qAmp^2`) per tick
||| into `u : EvolutionState` via `viewAsAntiBox eSrc`, decoupling into closed evolution once `eSrc == []`.
export
stepCoupledSourceFlow :
  (minDim : Nat) ->
  (qAmp : BoxInt) ->
  (EvolutionState, Configuration) ->
  (StreamStep (EvolutionState, Configuration), Nat, Nat)
stepCoupledSourceFlow minDim qAmp (u, eSrc) =
  let (uIn, nextSrc) =
        case viewAsAntiBox eSrc of
          EmptyVacuum       => (u, emptyRecBox)
          PopBlackBox k rst => (injectResidueBond u k qAmp, rst)
          PopRedBox   k rst => (injectResidueBond u k (negate qAmp), rst)
      (uNext, (yStep, sStep)) = stepDynamics minDim uIn
  in if yStep == 0 && sStep == 0 && nextSrc == emptyRecBox
       then (StreamDone, 0, 0)
       else (StreamYield (uNext, nextSrc), max 1 yStep, sStep)

||| Active bidirectional coupling of two evolving `EvolutionState` universes `(uA, uB)`
||| across any `seam : Box (Box BoxInt Configuration) Configuration` boundary mask (`maskByNestedBox`, zero global oracle).
export
stepCoupledUniversePair :
  (minDim : Nat) ->
  (seam : Box (Box BoxInt Configuration) Configuration) ->
  (qAmp : BoxInt) ->
  (EvolutionState, EvolutionState) ->
  (StreamStep (EvolutionState, EvolutionState), Nat, Nat)
stepCoupledUniversePair minDim seam qAmp (uA, uB) =
  let clampQ   = \w =>
        if w >= qAmp then qAmp
        else if w <= negate qAmp then negate qAmp
        else tdiv2Box w
      deltaPol = mapPruneNestedBox clampQ
                   (maskByNestedBox (subM (polarityBox uA) (polarityBox uB)) seam)
      deltaSt  = singletonBox FZ deltaPol
      (nA, (yA, sA)) = stepDynamics minDim (subM uA deltaSt)
      (nB, (yB, sB)) = stepDynamics minDim (uB <+> deltaSt)
  in if yA + yB == 0 && sA + sB == 0
       then (StreamDone, 0, 0)
       else (StreamYield (nA, nB), max 1 (yA + yB), sA + sB)
