---
title: FinSc-Lens README
---

# FinSc-Lens

**External observer library providing non-perturbing `ExternalLens`es (`zoomedStateLens`), bounded horizons, quenched `SupportResidue` skeletons, projective/frame readout reductions, and linear `Universe` lab runners over [`FinSc-SpaceTime`](../FinSc-SpaceTime) and [`FinSc-Box`](../FinSc-Box).**

`FinSc-Lens` branches independently off `FinSc-SpaceTime` alongside [`FinSc-Physics`](../FinSc-Physics), ensuring intrinsic physical laws remain strictly observer-independent:

```text
FinSc-Box (Layer 1: Pure Nested Box, RecBox, PolyNumber + Goh divisors, Space n, QuadraticTriple)
    │
    ▼
FinSc-SpaceTime (Layer 2: Time.{Horizon, Stream}, Geometry.{Affine, Projective} + 4-Channel Dynamics)
    ├──▶ FinSc-Physics (Operator Kernel) ──▶ FinSc-Action-Dynamics (91 Laws & Catalog)
    └──▶ FinSc-Lens (ExternalLens, Horizons, Projective & Frame Readouts, Universe Lab)
```

## Modules

- [`Lenses.idr`](src/FinScLens/Lenses.idr) — Observer zoom algebra (`zoomTime`, `zoomSpace`, `applyZoom`, `invertZoom`, `packZoomSpec`, `unpackZoomSpec`), passive `ExternalLens` (`zoomedRecBoxLens`, `zoomedStateLens`), `observeLinearWith`, `observeClosedLens`, and `composeExternalLens`.
- [`Horizons.idr`](src/FinScLens/Horizons.idr) — Observer `Time` / UV cutoffs (`HorizonSpec`, `mkPolyBoundHorizonSpec`, `observeHorizonFreeze`), `CloseSummary` (`classifyUniverseClose`) & `rootActivePeelWork`, quenched `SupportResidue` (`quenchStateSupport`), and `Dec`/`Subset` boundary validators.
- [`Measurements.idr`](src/FinScLens/Measurements.idr) — General readout summaries & star curvature (`QuadSummary`, `BandProbe`, `StarCurvatureReport`), spatial moment/flux/quadrupole reductions (`measureBandAxis`, `fieldCoreQuadranceShare`, `bandsEqualInBox`, `loadQuadrupoleAxes`), division-free projective/rotor-frame readouts (`measureBandDeflectionSpread`, `observeStateMoment`, `observeRotatedMoment`), and emergent dynamical star curvature (`opticalEdgeQuadrance`, `flatStar2D`, `flatStar3D`, `observeStarCurvature`).
- [`Lab.idr`](src/FinScLens/Lab.idr) — Linear `App1` `Universe` (`ClosedBox EvolutionState`) runners (`EndAudit`, `isValidEndAudit`, `universeEndAudit`, `bootInjectAndRun`, `bootInjectObserveAndClose`, `bootInjectAndRunTel`, `runUniverseEpoch0D`) plus open-reservoir & two-universe seam coupling drivers (`injectResidueBond`, `stepCoupledSourceFlow`, `stepCoupledUniversePair`).

## Building & Installing

```bash
cd FinSc-Box && idris2 --build finsc-box.ipkg && idris2 --install finsc-box.ipkg
cd ../FinSc-SpaceTime && idris2 --build finsc-spacetime.ipkg && idris2 --install finsc-spacetime.ipkg
cd ../FinSc-Lens && idris2 --build finsc-lens.ipkg && idris2 --install finsc-lens.ipkg
```

## License

Released under the MIT License.
