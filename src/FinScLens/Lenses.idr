module FinScLens.Lenses

import Control.App
import FinScBox
import FinScBox.MultisetCodec
import FinScSpaceTime

%default total

------------------------------------------------------------------------
-- 1. OBSERVER ZOOM SHIFTS & EXTERNAL NON-PERTURBING OBSERVATION (`ExternalLens`)
------------------------------------------------------------------------

||| Horizontal Time/Scale zoom (`alpha^shift * m`) assigning horizontal key shift to `Time`.
public export
zoomTime : MultisetWeight c => (shift : RecBox c) -> RecBox c -> RecBox c
zoomTime = shiftKeysRecBox

||| Vertical Space zoom (`wrapRecBox` / `unwrapRecBox`) assigning bracket depth to `Space`.
public export
zoomSpace : (MultisetWeight c, MultisetWeight d) => (shift : RecBox c) -> RecBox d -> RecBox d
zoomSpace = shiftDepthRecBox

||| Applies horizontal `zoomTime timeShift` followed by vertical `zoomSpace spaceShift` (short-circuiting `[]`).
public export
applyZoom : MultisetWeight c => (spaceShift, timeShift : RecBox c) -> RecBox c -> RecBox c
applyZoom spaceShift timeShift m =
  let tShifted = if isEmptyRecBox timeShift then m else zoomTime timeShift m
  in if isEmptyRecBox spaceShift then tShifted else zoomSpace spaceShift tShifted

||| Reverses a zoom transformation by applying `-spaceShift` vertically before `-timeShift` horizontally.
public export
invertZoom : MultisetWeight c => (spaceShift, timeShift : RecBox c) -> RecBox c -> RecBox c
invertZoom spaceShift timeShift m =
  let sUnshifted = if isEmptyRecBox spaceShift then m else zoomSpace (negateRecBox spaceShift) m
  in if isEmptyRecBox timeShift then sUnshifted else zoomTime (negateRecBox timeShift) sUnshifted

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

||| Passive `EvolutionState` lens projecting via `packStateToRoot` at `(spaceShift, timeShift)` with readout `proj`.
public export
zoomedStateLens : (spaceShift, timeShift : Configuration) -> (Configuration -> out) -> ExternalLens BoxInt EvolutionState out
zoomedStateLens sShift tShift proj = MkExternalLens packStateToRoot sShift tShift proj

||| Evaluates a passive `ExternalLens` on `uIn : a`, packaging the untouched value as a
||| linear `1 uOut : a` handle alongside a compile-time `QTT 0` non-perturbation witness `0 same : uOut = uIn`.
public export
observeLinearWith : {0 a : Type} -> MultisetWeight c => ExternalLens c a out -> (uIn : a) -> PureObservation uIn out
observeLinearWith lens uIn = observePure (applyExternalLens lens) uIn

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

------------------------------------------------------------------------
-- 2. ZERO-SUM ZOOM-SPEC CODEC & TEXT EVALUATOR
------------------------------------------------------------------------

||| Packs `(spaceShift, timeShift, payload)` into one 0D zero-sum `RecBox BoxInt`
||| (`{{spaceShift: +1}: +1, {timeShift: +2}: +2, {payload: -3}: -3}`, net sum = 0).
public export
packZoomSpec : (spaceShift, timeShift, payload : RecBox BoxInt) -> RecBox BoxInt
packZoomSpec sShift tShift payload =
  singletonRecBox (singletonRecBox sShift 1) 1 <+>
  singletonRecBox (singletonRecBox tShift 2) 2 <+>
  singletonRecBox (singletonRecBox payload (-3)) (-3)

||| Extracts `(spaceShift, timeShift, payload)` in O(1) top-level dispatch from a `packZoomSpec` multiset.
public export
unpackZoomSpec : RecBox BoxInt -> Maybe (RecBox BoxInt, RecBox BoxInt, RecBox BoxInt)
unpackZoomSpec spec =
  if recBoxNodeCount spec /= 3
    then Nothing
    else
      let (ms, mt, mp) =
            foldRecBox
              (\k, w, (accS, accT, accP) =>
                 if w == 1 then (extractSignedWrap 1 k, accT, accP)
                 else if w == 2 then (accS, extractSignedWrap 2 k, accP)
                 else if w == (-3) then (accS, accT, extractSignedWrap (-3) k)
                 else (accS, accT, accP))
              (Nothing, Nothing, Nothing)
              spec
      in case (ms, mt, mp) of
           (Just s, Just t, Just p) => Just (s, t, p)
           _                        => Nothing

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
0 prfZoomSpecRoundTrip :
  (let p1 = FinScLens.Lenses.packZoomSpec
              (FinScBox.RecBox.blackShift 1)
              (FinScBox.RecBox.redShift 2)
              FinScBox.RecBox.sampleUnitPairRecBox
       p0 = FinScLens.Lenses.packZoomSpec
              FinScBox.RecBox.emptyRecBox
              FinScBox.RecBox.emptyRecBox
              FinScBox.RecBox.emptyRecBox
   in (FinScBox.RecBox.totalMassRecBox p1 == 0) &&
      (FinScBox.RecBox.totalMassRecBox p0 == 0) &&
      (FinScLens.Lenses.unpackZoomSpec p1 ==
         Just (FinScBox.RecBox.blackShift 1, FinScBox.RecBox.redShift 2, FinScBox.RecBox.sampleUnitPairRecBox)) &&
      (FinScLens.Lenses.unpackZoomSpec p0 ==
         Just (FinScBox.RecBox.emptyRecBox, FinScBox.RecBox.emptyRecBox, FinScBox.RecBox.emptyRecBox))) = True
prfZoomSpecRoundTrip = Refl

public export
0 prfInvertZoomRoundTrip :
  (FinScLens.Lenses.invertZoom
     (FinScBox.RecBox.blackShift 1)
     (FinScBox.RecBox.blackShift 2)
     (FinScLens.Lenses.applyZoom
        (FinScBox.RecBox.blackShift 1)
        (FinScBox.RecBox.blackShift 2)
        FinScBox.RecBox.sampleUnitPairRecBox)
   == FinScBox.RecBox.sampleUnitPairRecBox) = True
prfInvertZoomRoundTrip = Refl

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
