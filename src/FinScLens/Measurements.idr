module FinScLens.Measurements

import FinScBox.BoxInt
import FinScBox.Interfaces
import FinScBox.Box
import FinScBox.HereditaryMSet
import FinScSpace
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

||| Canonical quadrance and signed net-sum summary `(qsInitQ, qsFinalQ, qsMaxQ, qsNetSum)`.
public export
record QuadSummary where
  constructor MkQuadSummary
  qsInitQ  : BoxInt
  qsFinalQ : BoxInt
  qsMaxQ   : BoxInt
  qsNetSum : BoxInt

public export
Eq QuadSummary where
  a == b = a.qsInitQ == b.qsInitQ && a.qsFinalQ == b.qsFinalQ && a.qsMaxQ == b.qsMaxQ && a.qsNetSum == b.qsNetSum

public export
Show QuadSummary where
  show q = "Q=" ++ show q.qsInitQ ++ "->" ++ show q.qsFinalQ ++ ", maxQ=" ++ show q.qsMaxQ ++ ", net=" ++ show q.qsNetSum

public export
isValidQuadSummary : QuadSummary -> Bool
isValidQuadSummary q = isValidQuadBounds q.qsInitQ q.qsFinalQ q.qsMaxQ

||| Monotonic non-increasing quadrance and exact zero-sum neutrality (`finalQ <= initQ`, `maxQ <= initQ`, `netSum == 0`).
public export
isConservedMonoQuad : QuadSummary -> Bool
isConservedMonoQuad q =
  q.qsNetSum == 0 && q.qsFinalQ <= q.qsInitQ && q.qsMaxQ <= q.qsInitQ

||| Transverse-band rational centroid `(probeX, probeY)` and integrated transverse flux `probeSy`.
public export
record BandProbe where
  constructor MkBandProbe
  probeX  : Proportion
  probeY  : Proportion
  probeSy : BoxInt

public export
Eq BandProbe where
  a == b = a.probeX == b.probeX && a.probeY == b.probeY && a.probeSy == b.probeSy

public export
Show BandProbe where
  show p = "(" ++ show p.probeX ++ ", " ++ show p.probeY ++ ", Sy=" ++ show p.probeSy ++ ")"

public export
isValidBandProbe : BandProbe -> Bool
isValidBandProbe p = isAffineRatio p.probeX && isAffineRatio p.probeY

||| Trajectory & quadrance readout for a localized excitation evolving under quadratic link exchanges.
public export
record ExcitationReport where
  constructor MkExcitationReport
  excProbe        : BandProbe
  excQuad         : QuadSummary
  activeWorkSteps : Nat

||| Sterling recognition predicate verifying finite affine `Proportion` centroids and quadrance bounds.
public export
isValidExcitationReport : ExcitationReport -> Bool
isValidExcitationReport r = isValidBandProbe r.excProbe && isValidQuadSummary r.excQuad

public export
Eq ExcitationReport where
  a == b =
    a.excProbe == b.excProbe &&
    a.excQuad == b.excQuad &&
    a.activeWorkSteps == b.activeWorkSteps

public export
Show ExcitationReport where
  show r =
    "ExcitationReport(probe=" ++ show r.excProbe ++
    ", " ++ show r.excQuad ++
    ", work=" ++ show r.activeWorkSteps ++ ")"

||| Readout comparing bound-dipole self-trapping under interaction load vs free linear dispersion.
public export
record SelfTrapReport where
  constructor MkSelfTrapReport
  stQuad    : QuadSummary
  coreShare : Proportion
  workSteps : Nat

||| Sterling recognition predicate verifying unit `coreShare` in `[0, 1]` and quadrance bounds.
public export
isValidSelfTrapReport : SelfTrapReport -> Bool
isValidSelfTrapReport r = isUnitShare r.coreShare && isValidQuadSummary r.stQuad

public export
Eq SelfTrapReport where
  a == b = a.stQuad == b.stQuad && a.coreShare == b.coreShare && a.workSteps == b.workSteps

public export
Show SelfTrapReport where
  show r =
    "SelfTrapReport(" ++ show r.stQuad ++
    ", coreShare=" ++ show r.coreShare ++
    ", work=" ++ show r.workSteps ++ ")"

||| Readout for equal-quadrance 2-body mutual deflection (with zero background dipole).
public export
record TwoBodyReport where
  constructor MkTwoBodyReport
  tbBot         : BandProbe
  tbTop         : BandProbe
  tbSingleBot   : BandProbe
  tbLinearBotSy : BoxInt
  tbQuad        : QuadSummary

||| Sterling recognition predicate verifying finite affine centroid `Proportion` fields and quadrance bounds.
public export
isValidTwoBodyReport : TwoBodyReport -> Bool
isValidTwoBodyReport r =
  isValidBandProbe r.tbBot &&
  isValidBandProbe r.tbTop &&
  isValidBandProbe r.tbSingleBot &&
  isValidQuadSummary r.tbQuad

public export
Eq TwoBodyReport where
  a == b =
    a.tbBot == b.tbBot &&
    a.tbTop == b.tbTop &&
    a.tbSingleBot == b.tbSingleBot &&
    a.tbLinearBotSy == b.tbLinearBotSy &&
    a.tbQuad == b.tbQuad

public export
Show TwoBodyReport where
  show r =
    "TwoBodyReport(dy=" ++ show (subProportion r.tbBot.probeY r.tbSingleBot.probeY) ++
    ", bot=" ++ show r.tbBot ++ ", top=" ++ show r.tbTop ++
    ", 1exc=" ++ show r.tbSingleBot ++ ", linSy=" ++ show r.tbLinearBotSy ++
    ", " ++ show r.tbQuad ++ ")"

||| Readout proving finite-speed `c = 1` causal cone propagation:
||| exact zero perturbation at spacelike separation (`t = 2`) followed by deflection at `t = 18`.
public export
record CausalLightConeReport where
  constructor MkCausalLightConeReport
  clSpacelikeExact : Bool
  clEarlyVacX      : Proportion
  clEarlyDp        : BandProbe
  clLateVacX       : Proportion
  clLateDp         : BandProbe

||| Sterling recognition predicate verifying finite affine cone centroid `Proportion`s (`den /= 0`).
public export
isValidCausalLightConeReport : CausalLightConeReport -> Bool
isValidCausalLightConeReport r =
  isAffineRatio r.clEarlyVacX && isAffineRatio r.clLateVacX &&
  isValidBandProbe r.clEarlyDp && isValidBandProbe r.clLateDp

public export
Eq CausalLightConeReport where
  a == b =
    a.clSpacelikeExact == b.clSpacelikeExact &&
    a.clEarlyVacX == b.clEarlyVacX &&
    a.clEarlyDp == b.clEarlyDp &&
    a.clLateVacX == b.clLateVacX &&
    a.clLateDp == b.clLateDp

public export
Show CausalLightConeReport where
  show r =
    "CausalLightCone(spacelikeExact=" ++ show r.clSpacelikeExact ++
    ", t2: VacX=" ++ show r.clEarlyVacX ++ " vs Dp=" ++ show r.clEarlyDp ++
    " -> t18: VacX=" ++ show r.clLateVacX ++ " vs Dp=" ++ show r.clLateDp ++ ")"

||| Readout for anisotropic directional load stress and quadrupole polarization (`sum_X L - sum_Y L`).
public export
record AnisotropicStressReport where
  constructor MkAnisotropicStressReport
  asQuadHoriz  : BoxInt
  asQuadVert   : BoxInt
  asProbeHoriz : BandProbe
  asProbeVert  : BandProbe
  asSymLoadOk  : Bool
  asNetSum     : BoxInt

||| Sterling recognition predicate verifying finite affine probe centroid `Proportion`s (`den /= 0`).
public export
isValidAnisotropicStressReport : AnisotropicStressReport -> Bool
isValidAnisotropicStressReport r =
  isValidBandProbe r.asProbeHoriz && isValidBandProbe r.asProbeVert

public export
Eq AnisotropicStressReport where
  a == b =
    a.asQuadHoriz == b.asQuadHoriz &&
    a.asQuadVert == b.asQuadVert &&
    a.asProbeHoriz == b.asProbeHoriz &&
    a.asProbeVert == b.asProbeVert &&
    a.asSymLoadOk == b.asSymLoadOk &&
    a.asNetSum == b.asNetSum

public export
Show AnisotropicStressReport where
  show r =
    "AnisotropicStress(Q_H=" ++ show r.asQuadHoriz ++
    ", Q_V=" ++ show r.asQuadVert ++
    ", probeH=" ++ show r.asProbeHoriz ++
    ", probeV=" ++ show r.asProbeVert ++
    ", dX=" ++ show (subProportion r.asProbeHoriz.probeX r.asProbeVert.probeX) ++
    ", sym=" ++ show r.asSymLoadOk ++
    ", net=" ++ show r.asNetSum ++ ")"

--------------------------------------------------------------------------------
-- 2. EXTERNAL SPATIAL MOMENTS, CORE QUADRANCE & LOAD QUADRUPOLE REDUCTIONS
--------------------------------------------------------------------------------

public export
inSpaceBox : {n : Nat} -> AxisBasis k -> (lo, hi : Space n) -> k -> Bool
inSpaceBox ax lo hi pos = go Z lo hi (ax.toSiteMSet pos)
  where
    go : {0 m : Nat} -> Nat -> Space m -> Space m -> PureMultiset -> Bool
    go _   []        []        _ = True
    go idx (l :: ls) (h :: hs) s =
      let c : SignedCoord
          c = cast (lookupKeyHMSet (axisAtom idx) s)
      in c >= l && c <= h && go (S idx) ls hs s

||| Exact rational share `[coreQ : totQ]` of `quadranceOf st.polarityMaxel` localized inside `[lo..hi]`.
public export
fieldCoreQuadranceShare : {n : Nat} -> GroupCoord k => AxisBasis k -> (lo, hi : Space n) -> EvolutionState k -> Proportion
fieldCoreQuadranceShare ax lo hi st =
  let inCore = inSpaceBox ax lo hi
      axes   = activeAxisAtomsOf ax st.polarityMaxel
      qM     = quadranceOf st.polarityMaxel
      totQ   = sumStoredMaxel qM
      cM     = filterMaxel (\a, b =>
                             if a == b
                               then inCore a
                               else maybe False inCore (findBox (\axKey, _ => canonLinkStart (ax.axisStep axKey) a b) axes))
                           qM
      cTot   = sumStoredMaxel cM
  in if totQ <= 0 then MkProportion 0 1 else safeAffineProp cTot totQ

public export
weightedMomentMSet : Ord k => AxisBasis k -> Box BoxInt k -> PureMultiset
weightedMomentMSet ax wBox = flattenHMSetBox (mapBox ax.toSiteMSet wBox)

public export
bandMomentsWithPol :
  GroupCoord k =>
  AxisBasis k ->
  (axisT : PureMultiset) ->
  (tLo, tHi : BoxInt) ->
  Maxel BoxInt k k DiagAntisymForm ->
  (Box BoxInt k, BoxInt, BoxInt, BoxInt)
bandMomentsWithPol ax axisT tLo tHi dPol =
  let bandPol    = filterBox (\a => let t = coordAlong ax axisT a in t >= tLo && t <= tHi) (diagBox dPol)
      qpBox      = bandPol .*. bandPol
      accQPol    = totalMassBox qpBox
      momentMSet = weightedMomentMSet ax qpBox
  in (bandPol, lookupKeyHMSet (axisAtom 0) momentMSet, lookupKeyHMSet axisT momentMSet, accQPol)

||| Transverse-axis (`axisT`, `tLo <= t <= tHi`) background-subtracted excitation readout,
||| composing `diagBox`, `offDiagMaxel`, `flattenHMSetBox`, and `<.> (contractRMaxel dFluxT <+> contractLMaxel dFluxT)`.
public export
measureBandAxis :
  GroupCoord k =>
  AxisBasis k ->
  (axisT : PureMultiset) ->
  (tLo, tHi : BoxInt) ->
  (st, bgSt : EvolutionState k) ->
  QuadSummary ->
  (workSteps : Nat) ->
  ExcitationReport
measureBandAxis ax axisT tLo tHi st bgSt quad workSteps =
  let dPol                       = subM st.polarityMaxel bgSt.polarityMaxel
      stepT                      = ax.axisStep axisT
      (bandPol, wX, wT, accQPol) = bandMomentsWithPol ax axisT tLo tHi dPol
      dFluxT                     = filterMaxel (\x, y => y == combine x stepT) (toGeneralMaxel (offDiagMaxel dPol))
      accFlux                    = bandPol <.> (contractRMaxel dFluxT <+> contractLMaxel dFluxT)
      probe                      = MkBandProbe (safeAffineProp wX accQPol) (safeAffineProp wT accQPol) accFlux
  in MkExcitationReport probe quad workSteps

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
  let fltP = filterMaxel (\a, b => inSpaceBox ax lo hi a && inSpaceBox ax lo hi b)
  in fltP (subM st.polarityMaxel bgSt.polarityMaxel) == fltP vacSt.polarityMaxel

||| Quadrupole polarization between axes `axA` and `axB`:
||| `sum_{a} L(a, a + step_A) - sum_{a} L(a, a + step_B)`.
public export
loadQuadrupoleAxes : GroupCoord k => AxisBasis k -> (axA, axB : PureMultiset) -> Maxel BoxInt k k SymForm -> BoxInt
loadQuadrupoleAxes ax axA axB loadM =
  let sA = ax.axisStep axA
      sB = ax.axisStep axB
  in sumStoredMaxel (filterMaxel (\a, b => isJust (canonLinkStart sA a b)) loadM) -
     sumStoredMaxel (filterMaxel (\a, b => isJust (canonLinkStart sB a b)) loadM)

--------------------------------------------------------------------------------
-- 3. PROJECTIVE PROPORTIONS, DEFLECTION SPREAD & EXTERNAL ROTOR-FRAME READOUTS
--------------------------------------------------------------------------------

||| Exact rational deflection spread between the `+X` beam direction and shifted centroid `(wX, wT - t0 * accQ)`.
public export
measureBandDeflectionSpread :
  GroupCoord k =>
  AxisBasis k ->
  (axisT : PureMultiset) ->
  (tLo, tHi : BoxInt) ->
  (t0 : BoxInt) ->
  (st, bgSt : EvolutionState k) ->
  Proportion
measureBandDeflectionSpread ax axisT tLo tHi t0 st bgSt =
  let (_, wX, wT, accQ) = bandMomentsWithPol ax axisT tLo tHi (subM st.polarityMaxel bgSt.polarityMaxel)
      dW                = wT - t0 * accQ
  in spreadBetween blueMetric (vec2Box 1 0) (vec2Box wX dW)

||| Extracts the 3D quadrance-weighted spatial moment vector `(M0, M1, M2)` over `Fin 3` externally.
public export
observeStateMoment3D : Ord k => AxisBasis k -> EvolutionState k -> Box BoxInt (Fin 3)
observeStateMoment3D ax st =
  let d          = diagBox st.polarityMaxel
      momentMSet = weightedMomentMSet ax (scaleBox (MkBoxInt 2) (d .*. d))
  in tabulateFinBox (\i => lookupKeyHMSet (axisAtom (finToNat i)) momentMSet)

||| External rotor-frame observation `actMaxelR (rotorActionMaxel g r)` on the 3D state moment (`st` untouched).
public export
observeRotatedMoment3D :
  Ord k =>
  AxisBasis k ->
  Maxel BoxInt (Fin 3) (Fin 3) SymForm ->
  Rotor ->
  EvolutionState k ->
  Box BoxInt (Fin 3)
observeRotatedMoment3D ax g r st = actMaxelR (rotorActionMaxel g r) (observeStateMoment3D ax st)

--------------------------------------------------------------------------------
-- 4. EMERGENT DYNAMICAL REGGE CURVATURE FROM CAUSAL `loadMaxel` PACING
--------------------------------------------------------------------------------

||| External intrinsic Regge vertex curvature readout on a 3-spoke star `(v0; v1, v2, v3)`:
||| - `rvFaceQuadrea12/23/31` : Archimedes quadreas `A_i` of the 3 face triangles (`> 0` = valid non-degenerate faces)
||| - `rvApexSpread12/23/31`  : exact rational apex spreads `s_i = A_i / (4 Q_a Q_b)` (`Proportion`)
||| - `rvGramDet`             : exact `detSymMaxel3 (gramFromQuadrances3 ...)` (`> 0` spherical, `0` flat, `< 0` saddle)
||| - `rvNormalizedDet`       : scale-free exact `Proportion` (`rvGramDet : (2 * paceScale)^6`)
public export
record ReggeVertexReport where
  constructor MkReggeVertexReport
  rvFaceQuadrea12 : BoxInt
  rvFaceQuadrea23 : BoxInt
  rvFaceQuadrea31 : BoxInt
  rvApexSpread12  : Proportion
  rvApexSpread23  : Proportion
  rvApexSpread31  : Proportion
  rvGramDet       : BoxInt
  rvNormalizedDet : Proportion

||| Sterling recognition predicate certifying 3 strictly non-degenerate face triangles (`A_i > 0`)
||| and finite affine spread / curvature `Proportion`s (`den /= 0`).
public export
isValidReggeVertexReport : ReggeVertexReport -> Bool
isValidReggeVertexReport r =
  r.rvFaceQuadrea12 > 0 &&
  r.rvFaceQuadrea23 > 0 &&
  r.rvFaceQuadrea31 > 0 &&
  isAffineRatio r.rvApexSpread12 &&
  isAffineRatio r.rvApexSpread23 &&
  isAffineRatio r.rvApexSpread31 &&
  isAffineRatio r.rvNormalizedDet

public export
Eq ReggeVertexReport where
  a == b =
    a.rvFaceQuadrea12 == b.rvFaceQuadrea12 &&
    a.rvFaceQuadrea23 == b.rvFaceQuadrea23 &&
    a.rvFaceQuadrea31 == b.rvFaceQuadrea31 &&
    a.rvApexSpread12 == b.rvApexSpread12 &&
    a.rvApexSpread23 == b.rvApexSpread23 &&
    a.rvApexSpread31 == b.rvApexSpread31 &&
    a.rvGramDet == b.rvGramDet &&
    a.rvNormalizedDet == b.rvNormalizedDet

public export
Show ReggeVertexReport where
  show r =
    "ReggeVertexReport(det=" ++ show r.rvGramDet ++
    ", normDet=" ++ show r.rvNormalizedDet ++
    ", faces=(" ++ show r.rvFaceQuadrea12 ++ "," ++ show r.rvFaceQuadrea23 ++ "," ++ show r.rvFaceQuadrea31 ++ ")" ++
    ", spreads=(" ++ show r.rvApexSpread12 ++ "," ++ show r.rvApexSpread23 ++ "," ++ show r.rvApexSpread31 ++ "))"

||| Dimension-polymorphic Euclidean quadrance `Q_blue(u, v) = sum_i (v_i - u_i)^2`
||| over any `AxisBasis k` (`Space n` or `PureMultiset`), strictly via `Box` algebra.
public export
siteEuclideanQuadrance : AxisBasis k -> k -> k -> BoxInt
siteEuclideanQuadrance ax u v =
  let (MkHMSet bU) = ax.toSiteMSet u
      (MkHMSet bV) = ax.toSiteMSet v
      diff         = subBox bV bU
  in diff <.> diff

||| Exact Bresenham pacing tick budget (`m0 * lagDiv`, or `1` when load pacing is disabled).
public export
opticalPaceScale : DynamicsParams -> BoxInt
opticalPaceScale p =
  if p.dpLagDiv > 0 && p.dpGenM0 > 0
    then p.dpGenM0 * p.dpLagDiv
    else 1

||| Effective Bresenham optical edge quadrance `(2 * B + max 0 (linkLoadSum load u v))^2 * Q_blue(u, v)`.
||| Scales uniformly under constant background load (preserving `det(2G) = 0`) and stretches radial
||| spokes near localized `loadMaxel` mass cores.
public export
opticalEdgeQuadrance : Ord k => AxisBasis k -> DynamicsParams -> Maxel BoxInt k k SymForm -> k -> k -> BoxInt
opticalEdgeQuadrance ax p loadM u v =
  let base2B = 2 * opticalPaceScale p
      rawC   = if p.dpLagDiv <= 0 then MkBoxInt 0 else linkLoadSum loadM u v
      c      = if rawC < 0 then MkBoxInt 0 else rawC
      nFac   = base2B + c
  in nFac * nFac * siteEuclideanQuadrance ax u v

||| Canonical flat 2D centroid star `(v0; v1, v2, v3)` around `c = [cx, cy]` at integer radius `r >= 1`:
||| Euclidean quadrances `(4, 5, 5; 13, 16, 13) * r^2` with `det(2G) = 0` identically.
public export
reggeStar2D : AxisBasis k -> (cx, cy, r : SignedCoord) -> (k, k, k, k)
reggeStar2D ax cx cy r =
  ( mkCoord ax [cx, cy]
  , mkCoord ax [cx + r + r, cy]
  , mkCoord ax [cx - r, cy + r + r]
  , mkCoord ax [cx - r, cy - r - r] )

||| Canonical flat 3D equilateral `120 deg` star in plane `x + y + z = const` around `c = [cx, cy, cz]`
||| at integer radius `r >= 1`: Euclidean quadrances `(2, 2, 2; 6, 6, 6) * r^2` with `det(2G) = 0` identically.
public export
reggeStar3D : AxisBasis k -> (cx, cy, cz, r : SignedCoord) -> (k, k, k, k)
reggeStar3D ax cx cy cz r =
  ( mkCoord ax [cx, cy, cz]
  , mkCoord ax [cx + r, cy - r, cz]
  , mkCoord ax [cx, cy + r, cz - r]
  , mkCoord ax [cx - r, cy, cz + r] )

||| External intrinsic Regge vertex curvature readout on any 3-spoke star `(v0; v1, v2, v3)`
||| derived strictly from `st.loadMaxel` and `DynamicsParams` (`st` untouched).
public export
observeReggeVertexStar :
  Ord k =>
  AxisBasis k ->
  DynamicsParams ->
  (v0, v1, v2, v3 : k) ->
  EvolutionState k ->
  ReggeVertexReport
observeReggeVertexStar ax p v0 v1 v2 v3 st =
  let qEdge = opticalEdgeQuadrance ax p st.loadMaxel
      q01   = qEdge v0 v1
      q02   = qEdge v0 v2
      q03   = qEdge v0 v3
      q12   = qEdge v1 v2
      q23   = qEdge v2 v3
      q31   = qEdge v3 v1
      a12   = archimedesQuadrea q01 q02 q12
      a23   = archimedesQuadrea q02 q03 q23
      a31   = archimedesQuadrea q03 q01 q31
      s12   = MkProportion a12 (4 * q01 * q02)
      s23   = MkProportion a23 (4 * q02 * q03)
      s31   = MkProportion a31 (4 * q03 * q01)
      detG  = detSymMaxel3 (gramFromQuadrances3 q01 q02 q03 q12 q23 q31)
      b2    = 2 * opticalPaceScale p
      b2Sq  = b2 * b2
      b2Six = b2Sq * b2Sq * b2Sq
  in MkReggeVertexReport a12 a23 a31 s12 s23 s31 detG (MkProportion detG b2Six)
