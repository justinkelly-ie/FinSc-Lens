module FinScLens.Measurements

import FinScBox
import FinScSpaceTime
import FinScLens.Horizons

%default total

--------------------------------------------------------------------------------
-- 1. EXTERNAL MEASUREMENT READOUT RECORDS
--------------------------------------------------------------------------------

public export
isValidQuadBounds : (initQ, finalQ, maxQ : BoxInt) -> Bool
isValidQuadBounds initQ finalQ maxQ =
  initQ >= 0 && finalQ >= 0 && initQ <= maxQ && finalQ <= maxQ

public export
isUnitShare : Proportion -> Bool
isUnitShare p =
  isAffineRatio p && propGe p (MkProportion 0 1) && propLe p (MkProportion 1 1)

public export
safeAffineProp : BoxInt -> BoxInt -> Proportion
safeAffineProp num den = if den == 0 then MkProportion 0 1 else MkProportion num den

||| Canonical quadrance and signed net-sum summary keyed over `Fin 4` (`0 = initQ`, `1 = finalQ`, `2 = maxQ`, `3 = netSum`).
||| Inherits `Eq`, `Ord`, `Show`, `Semigroup`, `Monoid`, `ZeroGroup`, and `MultisetAlgebra BoxInt`.
public export
QuadSummary : Type
QuadSummary = Box BoxInt (Fin 4)

public export
qsInitQ, qsFinalQ, qsMaxQ, qsNetSum : QuadSummary -> BoxInt
qsInitQ  = lookupBox FZ
qsFinalQ = lookupBox (FS FZ)
qsMaxQ   = lookupBox (FS (FS FZ))
qsNetSum = lookupBox (FS (FS (FS FZ)))

public export
mkQuadSummary : (initQ, finalQ, maxQ, netSum : BoxInt) -> QuadSummary
mkQuadSummary i f m n = fromSeqBox {n = 4} [i, f, m, n]

public export
isValidQuadSummary : QuadSummary -> Bool
isValidQuadSummary q = isValidQuadBounds (qsInitQ q) (qsFinalQ q) (qsMaxQ q)

||| Monotonic non-increasing quadrance and exact zero-sum neutrality (`finalQ <= initQ`, `maxQ <= initQ`, `netSum == 0`).
public export
isConservedMonoQuad : QuadSummary -> Bool
isConservedMonoQuad q =
  qsNetSum q == 0 && qsFinalQ q <= qsInitQ q && qsMaxQ q <= qsInitQ q

||| Transverse-band rational centroid `(probeX, probeY)` and integrated transverse flux `probeSy`.
public export
BandProbe : Type
BandProbe = (Proportion, Proportion, BoxInt)

public export
bpX, bpY : BandProbe -> Proportion
bpX (x, _, _) = x
bpY (_, y, _) = y

public export
bpSy : BandProbe -> BoxInt
bpSy (_, _, sy) = sy

public export
isValidBandProbe : BandProbe -> Bool
isValidBandProbe (x, y, _) = isAffineRatio x && isAffineRatio y

public export
showBandProbe : BandProbe -> String
showBandProbe (x, y, sy) =
  "(x=" ++ show x ++ ", y=" ++ show y ++ ", sy=" ++ show sy ++ ")"

||| Trajectory & quadrance readout `(excProbe, excQuad, activeWorkSteps)`.
public export
ExcitationReport : Type
ExcitationReport = (BandProbe, QuadSummary, Nat)

public export
erProbe : ExcitationReport -> BandProbe
erProbe (p, _, _) = p

public export
erQuad : ExcitationReport -> QuadSummary
erQuad (_, q, _) = q

public export
erWork : ExcitationReport -> Nat
erWork (_, _, w) = w

public export
isValidExcitationReport : ExcitationReport -> Bool
isValidExcitationReport (p, q, _) = isValidBandProbe p && isValidQuadSummary q

public export
showExcitationReport : ExcitationReport -> String
showExcitationReport (p, q, w) =
  "Excitation(probe=" ++ showBandProbe p ++ ", quad=" ++ show q ++ ", work=" ++ show w ++ ")"

||| Self-trapping readout `(stQuad, coreShare, workSteps)`.
public export
SelfTrapReport : Type
SelfTrapReport = (QuadSummary, Proportion, Nat)

public export
isValidSelfTrapReport : SelfTrapReport -> Bool
isValidSelfTrapReport (q, share, _) = isUnitShare share && isValidQuadSummary q

public export
showSelfTrapReport : SelfTrapReport -> String
showSelfTrapReport (q, sh, w) =
  "SelfTrap(quad=" ++ show q ++ ", coreShare=" ++ show sh ++ ", work=" ++ show w ++ ")"

||| Equal-quadrance 2-body mutual deflection readout `(tbBot, tbTop, tbSingleBot, tbLinearBotSy, tbQuad)`.
public export
TwoBodyReport : Type
TwoBodyReport = (BandProbe, BandProbe, BandProbe, BoxInt, QuadSummary)

public export
isValidTwoBodyReport : TwoBodyReport -> Bool
isValidTwoBodyReport (bot, top, sng, _, q) =
  isValidBandProbe bot && isValidBandProbe top && isValidBandProbe sng && isValidQuadSummary q

public export
showTwoBodyReport : TwoBodyReport -> String
showTwoBodyReport (b, t, s, l, q) =
  "TwoBody(bot=" ++ showBandProbe b ++ ", top=" ++ showBandProbe t ++
  ", singleBot=" ++ showBandProbe s ++ ", linBotSy=" ++ show l ++ ", quad=" ++ show q ++ ")"

||| Finite-speed `c = 1` causal cone readout `(spacelikeExact, earlyVacX, earlyDp, lateVacX, lateDp)`.
public export
CausalLightConeReport : Type
CausalLightConeReport = (Bool, Proportion, BandProbe, Proportion, BandProbe)

public export
isValidCausalLightConeReport : CausalLightConeReport -> Bool
isValidCausalLightConeReport (_, ev, ed, lv, ld) =
  isAffineRatio ev && isAffineRatio lv && isValidBandProbe ed && isValidBandProbe ld

public export
showCausalLightConeReport : CausalLightConeReport -> String
showCausalLightConeReport (ex, ev, ed, lv, ld) =
  "LightCone(spacelikeExact=" ++ show ex ++ ", earlyVacX=" ++ show ev ++
  ", earlyDp=" ++ showBandProbe ed ++ ", lateVacX=" ++ show lv ++ ", lateDp=" ++ showBandProbe ld ++ ")"

||| Anisotropic directional load stress readout `(quadHoriz, quadVert, probeHoriz, probeVert, symLoadOk, netSum)`.
public export
AnisotropicStressReport : Type
AnisotropicStressReport = (BoxInt, BoxInt, BandProbe, BandProbe, Bool, BoxInt)

public export
isValidAnisotropicStressReport : AnisotropicStressReport -> Bool
isValidAnisotropicStressReport (_, _, pH, pV, _, _) = isValidBandProbe pH && isValidBandProbe pV

public export
showAnisotropicStressReport : AnisotropicStressReport -> String
showAnisotropicStressReport (qH, qV, pH, pV, sym, net) =
  "AnisoStress(qH=" ++ show qH ++ ", qV=" ++ show qV ++
  ", probeH=" ++ showBandProbe pH ++ ", probeV=" ++ showBandProbe pV ++
  ", symLoad=" ++ show sym ++ ", net=" ++ show net ++ ")"

--------------------------------------------------------------------------------
-- 2. EXTERNAL SPATIAL MOMENTS, CORE QUADRANCE & LOAD QUADRUPOLE REDUCTIONS
--------------------------------------------------------------------------------

public export
inSpaceBox : {n : Nat} -> AxisBasis k -> (lo, hi : Space n) -> k -> Bool
inSpaceBox ax lo hi pos =
  let s = ax.toSiteRecBox pos
  in foldSpaceWithFin
       (\i, loC, ok =>
          ok &&
          let c : SignedCoord
              c = cast (lookupRecBox (axisAtom (finToNat i)) s)
          in c >= loC && c <= indexSpace i hi)
       True lo

||| Exact rational share `[coreQ : totQ]` of `quadranceOf (polarityBox st)` localized inside `[lo..hi]`.
public export
fieldCoreQuadranceShare : {n : Nat} -> GroupCoord k => AxisBasis k -> (lo, hi : Space n) -> EvolutionState k -> Proportion
fieldCoreQuadranceShare ax lo hi st =
  let inCore   = inSpaceBox ax lo hi
      pol      = polarityBox st
      axes     = activeAxisAtomsOf ax pol
      (dQ, oQ) = partitionDiagOffNested (quadranceOf pol)
      totQ     = stateQuadrance st
      cDiag    = totalMassBox (filterBox inCore (diagNested dQ))
      isCoreLk = \a, b => a < b && maybe False inCore (findBox (\axKey, _ => canonLinkStart (ax.axisStep axKey) a b) axes)
      cOff     = totalMassBox (contractRNested (filterNestedBox isCoreLk oQ))
      cTot     = cDiag + cOff
  in if totQ <= 0 then MkProportion 0 1 else safeAffineProp cTot totQ

public export
bandMomentsWithPol :
  GroupCoord k =>
  AxisBasis k ->
  (axisT : (RecBox BoxInt)) ->
  (tLo, tHi : BoxInt) ->
  Box (Box BoxInt k) k ->
  (Box BoxInt k, BoxInt, BoxInt, BoxInt)
bandMomentsWithPol ax axisT tLo tHi dPol =
  let bandPol      = filterBox (\a => let t = coordAlong ax axisT a in t >= tLo && t <= tHi) (diagNested dPol)
      qpBox        = bandPol .*. bandPol
      accQPol      = totalMassBox qpBox
      momentRecBox = flattenRecBoxWith ax.toSiteRecBox qpBox
  in (bandPol, lookupRecBox (axisAtom 0) momentRecBox, lookupRecBox axisT momentRecBox, accQPol)

||| Transverse-axis (`axisT`, `tLo <= t <= tHi`) background-subtracted excitation readout,
||| composing `diagNested`, `offDiagNested`, `filterNestedBox`, `flattenRecBox`, and `<.> (contractRNested dFluxT <+> contractLNested dFluxT)`.
public export
measureBandAxis :
  GroupCoord k =>
  AxisBasis k ->
  (axisT : (RecBox BoxInt)) ->
  (tLo, tHi : BoxInt) ->
  (st, bgSt : EvolutionState k) ->
  QuadSummary ->
  (workSteps : Nat) ->
  ExcitationReport
measureBandAxis ax axisT tLo tHi st bgSt quad workSteps =
  let dPol                       = subM (polarityBox st) (polarityBox bgSt)
      stepT                      = ax.axisStep axisT
      (bandPol, wX, wT, accQPol) = bandMomentsWithPol ax axisT tLo tHi dPol
      dFluxT                     = filterNestedBox (\x, y => y == combine x stepT) (offDiagNested dPol)
      accFlux                    = bandPol <.> (contractRNested dFluxT <+> contractLNested dFluxT)
      probe                      = (safeAffineProp wX accQPol, safeAffineProp wT accQPol, accFlux)
  in (probe, quad, workSteps)

||| Bit-for-bit check that `(st - bgSt)` matches `vacSt` identically on every polarity entry
||| inside the hyperbox `[lo..hi]` (confirming zero action-at-a-distance outside the `c = 1` cone).
public export
bandsEqualInBox :
  {n : Nat} ->
  Ord k =>
  AxisBasis k ->
  (lo, hi : Space n) ->
  (st, bgSt, vacSt : EvolutionState k) ->
  Bool
bandsEqualInBox ax lo hi st bgSt vacSt =
  let inBox = inSpaceBox ax lo hi
      fltP  = filterNestedBox (\a, b => inBox a && inBox b)
  in fltP (subM (polarityBox st) (polarityBox bgSt)) == fltP (polarityBox vacSt)

||| Quadrupole polarization between axes `axA` and `axB`:
||| `sum_{a} L(a, a + step_A) - sum_{a} L(a, a + step_B)`.
public export
loadQuadrupoleAxes : GroupCoord k => AxisBasis k -> (axA, axB : (RecBox BoxInt)) -> Box (Box BoxInt k) k -> BoxInt
loadQuadrupoleAxes ax axA axB loadM =
  let sumL = \axK =>
        let step = ax.axisStep axK
        in totalMassBox (contractRNested (filterNestedBox (\a, b => a < b && isJust (canonLinkStart step a b)) loadM))
  in sumL axA - sumL axB

--------------------------------------------------------------------------------
-- 3. PROJECTIVE PROPORTIONS, DEFLECTION SPREAD & EXTERNAL ROTOR-FRAME READOUTS
--------------------------------------------------------------------------------

||| Exact rational deflection spread between the `+X` beam direction and shifted centroid `(wX, wT - t0 * accQ)`.
public export
measureBandDeflectionSpread :
  GroupCoord k =>
  AxisBasis k ->
  (axisT : (RecBox BoxInt)) ->
  (tLo, tHi : BoxInt) ->
  (t0 : BoxInt) ->
  (st, bgSt : EvolutionState k) ->
  Proportion
measureBandDeflectionSpread ax axisT tLo tHi t0 st bgSt =
  let (_, wX, wT, accQ) = bandMomentsWithPol ax axisT tLo tHi (subM (polarityBox st) (polarityBox bgSt))
      dW                = wT - t0 * accQ
  in spreadBetween blueMetric (fromSeqBox {n = 2} [1, 0]) (fromSeqBox {n = 2} [wX, dW])

||| Extracts the dimension-free quadrance-weighted spatial moment vector keyed directly by emergent
||| operator-axes (`Configuration`) externally (`st` untouched).
public export
observeStateMoment : Ord k => AxisBasis k -> EvolutionState k -> Box BoxInt Configuration
observeStateMoment ax st =
  let d                   = diagNested (polarityBox st)
      MkRecBox momentTree = flattenRecBoxWith ax.toSiteRecBox (scaleBox (MkBoxInt 2) (d .*. d))
  in momentTree

||| External coordinate-free planar rotor observation `rotatePlanarVector g u1 u2` on the state moment (`st` untouched).
public export
observeRotatedMoment :
  Ord k =>
  AxisBasis k ->
  Box (Box BoxInt Configuration) Configuration ->
  (u1, u2 : Box BoxInt Configuration) ->
  EvolutionState k ->
  Box BoxInt Configuration
observeRotatedMoment ax g u1 u2 st =
  rotatePlanarVector g u1 u2 (observeStateMoment ax st)

--------------------------------------------------------------------------------
-- 4. EMERGENT DYNAMICAL STAR CURVATURE FROM CAUSAL `loadBox` PACING
--------------------------------------------------------------------------------

||| External intrinsic star-curvature readout on an `m`-spoke star `(apex; spokeAt)` (`m >= 3`):
||| `(rvFaceQuadreas, faceDenoms, rvGramDet, rvNormalizedDet)`.
||| (Historically: simplicial Regge vertex curvature.)
public export
StarCurvatureReport : Nat -> Type
StarCurvatureReport m = (Box BoxInt (Fin m), Box BoxInt (Fin m), BoxInt, Proportion)

public export
rvFaceQuadreas : StarCurvatureReport m -> Box BoxInt (Fin m)
rvFaceQuadreas (q, _, _, _) = q

public export
rvGramDet : StarCurvatureReport m -> BoxInt
rvGramDet (_, _, detG, _) = detG

public export
rvNormalizedDet : StarCurvatureReport m -> Proportion
rvNormalizedDet (_, _, _, p) = p

||| Sterling recognition predicate certifying `>= 3` strictly non-degenerate face triangles (`A_i > 0`, `4 Q_a Q_b > 0`)
||| and finite affine curvature `Proportion` (`den /= 0`).
public export
isValidStarCurvatureReport : {m : Nat} -> StarCurvatureReport m -> Bool
isValidStarCurvatureReport {m} (quads, denoms, _, normDet) =
  m >= 3 &&
  boxNonZeroCount quads == m &&
  allBox (\_, a => a > 0) quads &&
  boxNonZeroCount denoms == m &&
  allBox (\_, d => d > 0) denoms &&
  isAffineRatio normDet

||| Dimension-polymorphic Euclidean quadrance `Q_blue(u, v) = sum_i (v_i - u_i)^2`
||| over any `AxisBasis k` (`Space n` or `(RecBox BoxInt)`), strictly via `RecBox` algebra.
public export
siteEuclideanQuadrance : AxisBasis k -> k -> k -> BoxInt
siteEuclideanQuadrance ax u v =
  let diff = subM (ax.toSiteRecBox v) (ax.toSiteRecBox u)
  in diff <.> diff

||| Effective optical edge quadrance `(2 * paceScale + max 0 (linkLoadSum load u v))^2 * Q_blue(u, v)`
||| calibrated against external observer probe quadrance `probeQ` (`paceScale = max 1 probeQ`).
public export
opticalEdgeQuadrance : Ord k => AxisBasis k -> (probeQ : BoxInt) -> Box (Box BoxInt k) k -> k -> k -> BoxInt
opticalEdgeQuadrance ax probeQ loadM u v =
  let p      = if probeQ < MkBoxInt 1 then MkBoxInt 1 else probeQ
      base2B = MkBoxInt 2 * p
      rawC   = linkLoadSum loadM u v
      c      = if rawC < MkBoxInt 0 then MkBoxInt 0 else rawC
      nFac   = base2B + c
  in nFac * nFac * siteEuclideanQuadrance ax u v

||| Canonical flat 2D centroid star `(v0, spokeAt)` around `c = [cx, cy]` at integer radius `r >= 1`:
||| Euclidean quadrances `(4, 5, 5; 13, 16, 13) * r^2` with `det(2G) = 0` identically.
public export
flatStar2D : AxisBasis k -> (cx, cy, r : SignedCoord) -> (k, Fin 3 -> k)
flatStar2D ax cx cy r =
  ( mkCoord ax [cx, cy]
  , \case
      FZ        => mkCoord ax [cx + r + r, cy]
      FS FZ     => mkCoord ax [cx - r, cy + r + r]
      FS (FS _) => mkCoord ax [cx - r, cy - r - r] )

||| Canonical flat 3D equilateral `120 deg` star in plane `x + y + z = const` around `c = [cx, cy, cz]`
||| at integer radius `r >= 1`: Euclidean quadrances `(2, 2, 2; 6, 6, 6) * r^2` with `det(2G) = 0` identically.
public export
flatStar3D : AxisBasis k -> (cx, cy, cz, r : SignedCoord) -> (k, Fin 3 -> k)
flatStar3D ax cx cy cz r =
  ( mkCoord ax [cx, cy, cz]
  , \case
      FZ        => mkCoord ax [cx + r, cy - r, cz]
      FS FZ     => mkCoord ax [cx, cy + r, cz - r]
      FS (FS _) => mkCoord ax [cx - r, cy, cz + r] )

||| External intrinsic star-curvature readout on any `(S m)`-spoke star `(v0, spokeAt)`
||| derived strictly from `loadBox st` and observer `probeQ` (`st` untouched).
||| (Historically: simplicial Regge vertex curvature.)
public export
observeStarCurvature :
  {m : Nat} ->
  Ord k =>
  AxisBasis k ->
  (probeQ : BoxInt) ->
  (v0 : k) ->
  (spokeAt : Fin (S m) -> k) ->
  EvolutionState k ->
  StarCurvatureReport (S m)
observeStarCurvature {m} ax probeQ v0 spokeAt st =
  let qEdge  = opticalEdgeQuadrance ax probeQ (loadBox st)
      vertAt : Fin (S (S m)) -> k
      vertAt FZ     = v0
      vertAt (FS i) = spokeAt i
      edgeQ  = tabulateFinBox (\a => tabulateFinBox (\b => if a == b then MkBoxInt 0 else qEdge (vertAt a) (vertAt b)))
      gramM  = gramFromEdgeQuadrances edgeQ
      faceAt = \i =>
        let j = nextFin i
        in (lookupNestedBox FZ (FS i) edgeQ, lookupNestedBox FZ (FS j) edgeQ, lookupNestedBox (FS i) (FS j) edgeQ)
      quads  = tabulateFinBox (\i => let (qa, qb, qc) = faceAt i in quadreaPoly qa qb qc)
      denoms = tabulateFinBox (\i => let (qa, qb, _)  = faceAt i in 4 * qa * qb)
      detG   = det gramM
      p      = if probeQ < MkBoxInt 1 then MkBoxInt 1 else probeQ
      b2     = MkBoxInt 2 * p
      b2Sq   = b2 * b2
      b2Norm = iterateN (S m) (* b2Sq) 1
  in (quads, denoms, detG, MkProportion detG b2Norm)
  where
    nextFin : {r : Nat} -> Fin (S r) -> Fin (S r)
    nextFin {r = Z}   FZ     = FZ
    nextFin {r = S _} FZ     = FS FZ
    nextFin {r = S w} (FS i) =
      case nextFin {r = w} i of
        FZ   => FZ
        FS j => FS (FS j)
