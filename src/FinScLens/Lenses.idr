module FinScLens.Lenses

import Control.App
import FinScBox
import FinScBox.MultisetCodec
import FinScSpaceTime.Time.Horizon
import FinScSpaceTime.Dynamics.Universe

%default total

------------------------------------------------------------------------
-- EXTERNAL NON-PERTURBING OBSERVATION (`ExternalLens` & `observeClosedLens`)
------------------------------------------------------------------------

||| Passive external lens supporting Space zoom (`zoomSpace`) and Time zoom (`zoomTime`)
||| without ever modifying the observed state.
public export
record ExternalLens (c : Type) (src : Type) (out : Type) where
  constructor MkExternalLens
  focus      : src -> RecBox c
  spaceShift : RecBox c
  timeShift  : RecBox c
  project    : RecBox c -> out

||| Evaluates an `ExternalLens` strictly on a passive focus projection (`src` untouched).
||| Short-circuits `zoomTime` and `zoomSpace` when shifts equal `emptyRecBox`.
public export
applyExternalLens : MultisetWeight c => ExternalLens c src out -> src -> out
applyExternalLens lens s =
  lens.project (applyZoom lens.spaceShift lens.timeShift (lens.focus s))

||| Identity-focus `RecBox c` lens at `(spaceShift, timeShift)` with readout `proj`.
public export
zoomedRecBoxLens : (spaceShift, timeShift : RecBox c) -> (RecBox c -> out) -> ExternalLens c (RecBox c) out
zoomedRecBoxLens sShift tShift proj = MkExternalLens (\m => m) sShift tShift proj

||| Evaluates a passive `ExternalLens` on `uIn : a`, packaging the untouched value as a
||| linear `1 uOut : a` handle alongside a compile-time `QTT 0` non-perturbation witness `0 same : uOut = uIn`.
public export
observeLinearWith : {0 a : Type} -> MultisetWeight c => ExternalLens c a out -> (uIn : a) -> PureObservation uIn out
observeLinearWith lens uIn = MkPureObs uIn (applyExternalLens lens uIn) Refl

||| Non-perturbing external `ExternalLens` observation on a linear `ClosedBox s`.
export
observeClosedLens : MultisetWeight c => ExternalLens c s out -> (1 u : ClosedBox s) -> App1 e (PureObservation u out)
observeClosedLens lens u = observeClosedPure (applyExternalLens lens) u

||| Composes two pure focus/readout `ExternalLens` stages additively on observer `(spaceShift, timeShift)`
||| coordinates via `unionRecBox` (`[+1, -1] = []`), keeping `focus = inner.focus` and `project = outer.project`.
public export
composeExternalLens : MultisetWeight c => ExternalLens c (RecBox c) out -> ExternalLens c src (RecBox c) -> ExternalLens c src out
composeExternalLens outer inner =
  MkExternalLens
    inner.focus
    (unionRecBox inner.spaceShift outer.spaceShift)
    (unionRecBox inner.timeShift outer.timeShift)
    outer.project

||| Passive `ExternalLens` evaluating `evalHomogPoly deg m num den` without mutating `m`.
public export
homogPolyLens : (deg : Nat) -> (num, den : BoxInt) -> ExternalLens BoxInt (RecBox BoxInt) BoxInt
homogPolyLens deg num den = zoomedRecBoxLens emptyRecBox emptyRecBox (\m => evalHomogPoly deg m num den)

------------------------------------------------------------------------
-- LOADABLE ZOOM-SPEC TEXT CODEC & EVALUATOR
------------------------------------------------------------------------

||| Serializes `(spaceShift, timeShift, payload)` as a canonical 0D zero-sum `RecBox BoxInt` string.
public export
encodeZoomSpec : (spaceShift, timeShift, payload : RecBox BoxInt) -> String
encodeZoomSpec sShift tShift payload = renderRecBox (packZoomSpec sShift tShift payload)

||| Interprets a serialized zoom-spec string into `((spaceShift, timeShift), unzoomedPayload, zoomedPayload)`.
public export
interpretZoomSpec : String -> Maybe ((RecBox BoxInt, RecBox BoxInt), RecBox BoxInt, RecBox BoxInt)
interpretZoomSpec txt = do
  Element specM _           <- decodeCanonicalRecBox txt
  (sShift, tShift, payload) <- unpackZoomSpec specM
  Just ((sShift, tShift), payload, applyZoom sShift tShift payload)

public export
0 prfExternalLensZeroShiftIsId :
  FinScLens.Lenses.applyExternalLens
    (FinScLens.Lenses.zoomedRecBoxLens FinScBox.RecBox.emptyRecBox FinScBox.RecBox.emptyRecBox (\m => m))
    FinScBox.RecBox.sampleUnitPairRecBox
  = FinScBox.RecBox.sampleUnitPairRecBox
prfExternalLensZeroShiftIsId = Refl

public export
0 prfExternalLensSpaceZoomMatches :
  FinScLens.Lenses.applyExternalLens
    (FinScLens.Lenses.zoomedRecBoxLens (blackShift 1) FinScBox.RecBox.emptyRecBox (\m => m))
    FinScBox.RecBox.sampleUnitPairRecBox
  = zoomSpace (blackShift 1) FinScBox.RecBox.sampleUnitPairRecBox
prfExternalLensSpaceZoomMatches = Refl

public export
0 prfExternalLensTimeZoomMatches :
  FinScLens.Lenses.applyExternalLens
    (FinScLens.Lenses.zoomedRecBoxLens FinScBox.RecBox.emptyRecBox (blackShift 1) (\m => m))
    FinScBox.RecBox.sampleUnitPairRecBox
  = zoomTime (blackShift 1) FinScBox.RecBox.sampleUnitPairRecBox
prfExternalLensTimeZoomMatches = Refl

public export
0 prfComposeExternalLensCancels :
  FinScLens.Lenses.applyExternalLens
    (FinScLens.Lenses.composeExternalLens
      (FinScLens.Lenses.zoomedRecBoxLens (redShift 1) (redShift 2) (\m => m))
      (FinScLens.Lenses.zoomedRecBoxLens (blackShift 1) (blackShift 2) (\m => m)))
    FinScBox.RecBox.sampleUnitPairRecBox
  = FinScBox.RecBox.sampleUnitPairRecBox
prfComposeExternalLensCancels = Refl

public export
0 prfExternalLensMultisetBit :
  (let m0 = the (RecBox MultisetBit) (singletonRecBox emptyRecBox OneBit)
       l0 = FinScLens.Lenses.zoomedRecBoxLens m0 emptyRecBox totalMassRecBox
   in FinScLens.Lenses.applyExternalLens l0 m0 == OneBit) = True
prfExternalLensMultisetBit = Refl

public export
0 prfInterpretZoomSpecRoundTrip :
  (let specTxt = FinScLens.Lenses.encodeZoomSpec
                   (FinScBox.RecBox.blackShift 1)
                   (FinScBox.RecBox.blackShift 2)
                   FinScBox.RecBox.sampleUnitPairRecBox
   in case FinScLens.Lenses.interpretZoomSpec specTxt of
        Nothing => False
        Just ((sShift, tShift), unzoomed, zoomed) =>
          (sShift == FinScBox.RecBox.blackShift 1) &&
          (tShift == FinScBox.RecBox.blackShift 2) &&
          (unzoomed == FinScBox.RecBox.sampleUnitPairRecBox) &&
          (zoomed == applyZoom sShift tShift unzoomed) &&
          (invertZoom sShift tShift zoomed == unzoomed)) = True
prfInterpretZoomSpecRoundTrip = Refl
