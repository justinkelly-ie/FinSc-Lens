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

||| Channels indexing `QuadSummary`: initial, final, peak quadrances, and signed net sum.
public export
data QuadChannel = InitQ | FinalQ | MaxQ | NetSum

public export
quadChannelRank : QuadChannel -> Nat
quadChannelRank InitQ  = 0
quadChannelRank FinalQ = 1
quadChannelRank MaxQ   = 2
quadChannelRank NetSum = 3

public export
Eq QuadChannel where
  (==) = eqBy quadChannelRank

public export
Ord QuadChannel where
  compare = compareBy quadChannelRank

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
