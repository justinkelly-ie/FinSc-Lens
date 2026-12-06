module FinScLens.Measurements

import FinScBox.BoxInt
import FinScBox.Interfaces
import FinScBox.Box
import FinScBox.RecBox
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

||| Channels indexing `QuadSummary`: initial, final, peak quadrances, and signed net sum.
public export
data QuadChannel = InitQ | FinalQ | MaxQ | NetSum

public export
Eq QuadChannel where
  InitQ  == InitQ  = True
  FinalQ == FinalQ = True
  MaxQ   == MaxQ   = True
  NetSum == NetSum = True
  _      == _      = False

public export
Ord QuadChannel where
  compare InitQ  InitQ  = EQ
  compare InitQ  _      = LT
  compare FinalQ InitQ  = GT
  compare FinalQ FinalQ = EQ
  compare FinalQ _      = LT
  compare MaxQ   NetSum = LT
  compare MaxQ   MaxQ   = EQ
  compare MaxQ   _      = GT
  compare NetSum NetSum = EQ
  compare NetSum _      = GT

public export
Show QuadChannel where
  show InitQ  = "initQ"
  show FinalQ = "finalQ"
  show MaxQ   = "maxQ"
  show NetSum = "net"

||| Canonical quadrance and signed net-sum summary keyed over `QuadChannel`.
||| Inherits `Eq`, `Ord`, `Show`, `Semigroup`, `Monoid`, `ZeroGroup`, and `MultisetAlgebra BoxInt`.
public export
QuadSummary : Type
QuadSummary = Box BoxInt QuadChannel

public export
qsInitQ, qsFinalQ, qsMaxQ, qsNetSum : QuadSummary -> BoxInt
qsInitQ  = lookupBox InitQ
qsFinalQ = lookupBox FinalQ
qsMaxQ   = lookupBox MaxQ
qsNetSum = lookupBox NetSum

public export
mkQuadSummary : (initQ, finalQ, maxQ, netSum : BoxInt) -> QuadSummary
mkQuadSummary i f m n = fromListBox [(InitQ, i), (FinalQ, f), (MaxQ, m), (NetSum, n)]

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
weightedMomentRecBox : Ord k => AxisBasis k -> Box BoxInt k -> RecBox BoxInt
weightedMomentRecBox ax = flattenRecBoxWith ax.toSiteRecBox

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
      momentRecBox = weightedMomentRecBox ax qpBox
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

||| Extracts the 3D quadrance-weighted spatial moment vector `(M0, M1, M2)` over `Fin 3` externally.
public export
observeStateMoment3D : Ord k => AxisBasis k -> EvolutionState k -> Box BoxInt (Fin 3)
observeStateMoment3D ax st =
  let d            = diagNested (polarityBox st)
      momentRecBox = weightedMomentRecBox ax (scaleBox (MkBoxInt 2) (d .*. d))
  in tabulateFinBox (\i => lookupRecBox (axisAtom (finToNat i)) momentRecBox)

||| External frame observation `actNestedR (frameActionBox g x v)` on the 3D state moment (`st` untouched).
public export
observeRotatedMoment3D :
  Ord k =>
  AxisBasis k ->
  Box (Box BoxInt (Fin 3)) (Fin 3) ->
  BoxInt ->
  Box BoxInt (Fin 3) ->
  EvolutionState k ->
  Box BoxInt (Fin 3)
observeRotatedMoment3D ax g x v st = actNestedR (frameActionBox g x v) (observeStateMoment3D ax st)

--------------------------------------------------------------------------------
-- 4. EMERGENT DYNAMICAL REGGE CURVATURE FROM CAUSAL `loadBox` PACING
--------------------------------------------------------------------------------

||| External intrinsic Regge vertex curvature readout on an `m`-spoke star `(apex; spokeAt)` (`m >= 3`):
||| - `rvFaceQuadreas`  : `Box BoxInt (Fin m)` of Archimedes quadreas `A_i` (`> 0` = non-degenerate faces)
||| - `rvFaceDenoms`    : `Box BoxInt (Fin m)` of spread denominators `4 * Q_a * Q_b` (`> 0`)
||| - `rvGramDet`       : exact `det gramM` (`> 0` spherical, `0` flat, `< 0` saddle)
||| - `rvNormalizedDet` : scale-free exact `Proportion` (`rvGramDet : (2 * paceScale)^(2 * m)`)
public export
record ReggeVertexReport (m : Nat) where
  constructor MkReggeVertexReport
  rvFaceQuadreas  : Box BoxInt (Fin m)
  rvFaceDenoms    : Box BoxInt (Fin m)
  rvGramDet       : BoxInt
  rvNormalizedDet : Proportion

public export
apexSpreadAt : Fin m -> ReggeVertexReport m -> Proportion
apexSpreadAt i r = MkProportion (lookupBox i r.rvFaceQuadreas) (lookupBox i r.rvFaceDenoms)

||| Sterling recognition predicate certifying `>= 3` strictly non-degenerate face triangles (`A_i > 0`, `4 Q_a Q_b > 0`)
||| and finite affine curvature `Proportion` (`den /= 0`).
public export
isValidReggeVertexReport : {m : Nat} -> ReggeVertexReport m -> Bool
isValidReggeVertexReport {m} r =
  m >= 3 &&
  boxNonZeroCount r.rvFaceQuadreas == m &&
  allBox (\_, a => a > 0) r.rvFaceQuadreas &&
  boxNonZeroCount r.rvFaceDenoms == m &&
  allBox (\_, d => d > 0) r.rvFaceDenoms &&
  isAffineRatio r.rvNormalizedDet

public export
Eq (ReggeVertexReport m) where
  a == b =
    a.rvFaceQuadreas == b.rvFaceQuadreas &&
    a.rvFaceDenoms == b.rvFaceDenoms &&
    a.rvGramDet == b.rvGramDet &&
    a.rvNormalizedDet == b.rvNormalizedDet

public export
Show (ReggeVertexReport m) where
  show r =
    "ReggeVertexReport(det=" ++ show r.rvGramDet ++
    ", normDet=" ++ show r.rvNormalizedDet ++
    ", faces=" ++ show r.rvFaceQuadreas ++
    ", denoms=" ++ show r.rvFaceDenoms ++ ")"

||| Dimension-polymorphic Euclidean quadrance `Q_blue(u, v) = sum_i (v_i - u_i)^2`
||| over any `AxisBasis k` (`Space n` or `(RecBox BoxInt)`), strictly via `RecBox` algebra.
public export
siteEuclideanQuadrance : AxisBasis k -> k -> k -> BoxInt
siteEuclideanQuadrance ax u v =
  let diff = subM (ax.toSiteRecBox v) (ax.toSiteRecBox u)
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
||| spokes near localized `loadBox` mass cores.
public export
opticalEdgeQuadrance : Ord k => AxisBasis k -> DynamicsParams -> Box (Box BoxInt k) k -> k -> k -> BoxInt
opticalEdgeQuadrance ax p loadM u v =
  let base2B = 2 * opticalPaceScale p
      rawC   = if p.dpLagDiv <= 0 then MkBoxInt 0 else linkLoadSum loadM u v
      c      = if rawC < 0 then MkBoxInt 0 else rawC
      nFac   = base2B + c
  in nFac * nFac * siteEuclideanQuadrance ax u v

||| Canonical flat 2D centroid star `(v0, spokeAt)` around `c = [cx, cy]` at integer radius `r >= 1`:
||| Euclidean quadrances `(4, 5, 5; 13, 16, 13) * r^2` with `det(2G) = 0` identically.
public export
reggeStar2D : AxisBasis k -> (cx, cy, r : SignedCoord) -> (k, Fin 3 -> k)
reggeStar2D ax cx cy r =
  ( mkCoord ax [cx, cy]
  , \case
      FZ        => mkCoord ax [cx + r + r, cy]
      FS FZ     => mkCoord ax [cx - r, cy + r + r]
      FS (FS _) => mkCoord ax [cx - r, cy - r - r] )

||| Canonical flat 3D equilateral `120 deg` star in plane `x + y + z = const` around `c = [cx, cy, cz]`
||| at integer radius `r >= 1`: Euclidean quadrances `(2, 2, 2; 6, 6, 6) * r^2` with `det(2G) = 0` identically.
public export
reggeStar3D : AxisBasis k -> (cx, cy, cz, r : SignedCoord) -> (k, Fin 3 -> k)
reggeStar3D ax cx cy cz r =
  ( mkCoord ax [cx, cy, cz]
  , \case
      FZ        => mkCoord ax [cx + r, cy - r, cz]
      FS FZ     => mkCoord ax [cx, cy + r, cz - r]
      FS (FS _) => mkCoord ax [cx - r, cy, cz + r] )

||| External intrinsic Regge vertex curvature readout on any `(S m)`-spoke star `(v0, spokeAt)`
||| derived strictly from `loadBox st` and `DynamicsParams` (`st` untouched).
public export
observeReggeVertexStar :
  {m : Nat} ->
  Ord k =>
  AxisBasis k ->
  DynamicsParams ->
  (v0 : k) ->
  (spokeAt : Fin (S m) -> k) ->
  EvolutionState k ->
  ReggeVertexReport (S m)
observeReggeVertexStar {m} ax p v0 spokeAt st =
  let qEdge  = opticalEdgeQuadrance ax p (loadBox st)
      gramM  = tabulateFinBox (\i => tabulateFinBox (\j => qEdge v0 (spokeAt i) + qEdge v0 (spokeAt j) - qEdge (spokeAt i) (spokeAt j)))
      faceAt = \i =>
        let va = spokeAt i
            vb = spokeAt (nextFin i)
        in (qEdge v0 va, qEdge v0 vb, qEdge va vb)
      quads  = tabulateFinBox (\i => let (qa, qb, qc) = faceAt i in archimedesQuadrea qa qb qc)
      denoms = tabulateFinBox (\i => let (qa, qb, _)  = faceAt i in 4 * qa * qb)
      detG   = det gramM
      b2Sq   = let b2 = 2 * opticalPaceScale p in b2 * b2
      b2Norm = iterateN (S m) (* b2Sq) 1
  in MkReggeVertexReport quads denoms detG (MkProportion detG b2Norm)
  where
    nextFin : {r : Nat} -> Fin (S r) -> Fin (S r)
    nextFin {r = Z}   FZ     = FZ
    nextFin {r = S _} FZ     = FS FZ
    nextFin {r = S w} (FS i) =
      case nextFin {r = w} i of
        FZ   => FZ
        FS j => FS (FS j)
