# Changelog

## aqp 2.3.3 (development)

CRAN release: 2026-10-28

- updates to
  [`warpHorizons()`](https://ncss-tech.github.io/aqp/reference/warpHorizons.md):
  - fixed minor bug with rounding when specifying `scaleTo` argument
  - new argument `equalize` for computing warping parameters which
    result in horizons of equal thickness

## aqp 2.3.2 (2026-04-29)

CRAN release: 2026-04-30

- CRAN release
- [`fixOverlap()`](https://ncss-tech.github.io/aqp/reference/fixOverlap.md)
  gains new method ‘hybrid’, useful for nudging sketches or labels to
  avoid overlap

## aqp 2.3.2 (2026-04-29)

CRAN release: 2026-04-30

- new function
  [`formatMunsell()`](https://ncss-tech.github.io/aqp/reference/formatMunsell.md)
  for safely formatting Munsell colors from hue, value, and chroma
- [`launderMunsell()`](https://ncss-tech.github.io/aqp/reference/launderMunsell.md)
  gains additional formatting fixes / failures to NA
- new option to enable function verbosity:
  `options(.aqp.verbose = TRUE)` default: `FALSE`
- added N 1/ chip to Munsell LUT and estimated neutral chip reflectance
  spectra
- slight adjustments to Munsell neutral chips:
  - N 2-7 (darker)
  - N 9-9.5/ (lighter)
- [`estimateSoilColor()`](https://ncss-tech.github.io/aqp/reference/estimateSoilColor.md)
  much faster when given duplicate colors to estimate

## aqp 2.3.1 (2026-03-19)

CRAN release: 2026-03-20

- CRAN release
- new example data `Ohz.colors`, useful for estimating organic soil
  material color
- new function
  [`launderMunsell()`](https://ncss-tech.github.io/aqp/reference/launderMunsell.md)
  for fixing encoding of neutral colors
- new function
  [`validateMunsell()`](https://ncss-tech.github.io/aqp/reference/validateMunsell.md)
  for checking Munsell color notation
  ([\#339](https://github.com/ncss-tech/aqp/issues/339))
- [`colorVariation()`](https://ncss-tech.github.io/aqp/reference/colorVariation.md)
  updates:
  - new method ‘L1’ for comparing colors to L1-median (requires Gmedian
    package)
  - fixed bug when `m` contains non-standard Munsell notation
- [`estimateSoilColor()`](https://ncss-tech.github.io/aqp/reference/estimateSoilColor.md)
  updates:
  - gains new arguments `method` and `returnMunsell`
  - Procrustes-based model updated from larger database of mineral soils
  - new OLS-based model added, select with `method = 'ols'`
  - detailed descriptions of methods added to manual page
  - expanded demonstration in Munsell Color Conversion vignette
- new argument to
  [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  -\> `offset.id` used to manually adjust vertical offset to all profile
  IDs (c/o Daniel Saurette)
- bug fix in
  [`col2Munsell()`](https://ncss-tech.github.io/aqp/reference/col2Munsell.md)
  when passed 0-length character
- bug fix in `plotSPC(x, max.depth != NULL)` when `x` contains
  degenerate profiles (no horizons)
- bug fix in
  [`colorChart()`](https://ncss-tech.github.io/aqp/reference/colorChart.md)
  when using groups and neutral colors
- bug fix in
  [`soilColorSignature()`](https://ncss-tech.github.io/aqp/reference/soilColorSignature.md),
  NA incorrectly interpreted when `color` argument is supplied hex
  encoded sRGB
- bug fix in
  [`soilColorSignature()`](https://ncss-tech.github.io/aqp/reference/soilColorSignature.md),
  [`cluster::pam()`](https://rdrr.io/pkg/cluster/man/pam.html)
  optimization would very rarely hang
  - seems to be a problem with (`pamonce = >=5`) - AMELAR OSD, moist
    colors
- major changes to
  [`hzAbove()`](https://ncss-tech.github.io/aqp/reference/hzOffset.md)
  and
  [`hzBelow()`](https://ncss-tech.github.io/aqp/reference/hzOffset.md):
  - new default: `offset = NULL` selects all horizons above or below
    reference horizons
  - new argument `single` for lumping multiple reference horizons into a
    contiguous composite
  - new examples with graphical explanation
- major changes to
  [`addBracket()`](https://ncss-tech.github.io/aqp/reference/addBracket.md):
  - when not specified, horizon depth names taken from last call to
    [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  - new arguments: `labcol` (label column), `agg` (aggregate multiple
    brackets / profile), `hzDepths` (override bracket top and bottom
    depth column names)
- code-completion and preview for SPC objects in RStudio
  ([@brownag](https://github.com/brownag))

## aqp 2.3 (2026-01-16)

CRAN release: 2026-01-17

- CRAN release
- aqp now requires R \>= 4.1
- stringr package removed from imports
  ([\#331](https://github.com/ncss-tech/aqp/issues/331))
- updated CIELAB and sRGB color coordinates for Munsell neutral chips,
  based on direct measurement
  ([\#332](https://github.com/ncss-tech/aqp/issues/332))
- added estimated spectra for Munsell neutral chips
  ([\#332](https://github.com/ncss-tech/aqp/issues/332))
- new function
  [`mu_confusion_matrix()`](https://ncss-tech.github.io/aqp/reference/mu_confusion_matrix.md)
  ([@smroecker](https://github.com/smroecker))
- new function
  [`colorVariation()`](https://ncss-tech.github.io/aqp/reference/colorVariation.md)
  for describing color variation in terms of average human color
  perception
- new function
  [`shuffle()`](https://ncss-tech.github.io/aqp/reference/shuffle.md)
  for re-ordering horizon data or horizons within a
  `SoilProfileCollection` object
  ([\#328](https://github.com/ncss-tech/aqp/issues/328))
- [`.detectColorSpec()`](https://ncss-tech.github.io/aqp/reference/dot-detectColorSpec.md)
  is a new internal function for detecting a color specification
- [`colorContrast()`](https://ncss-tech.github.io/aqp/reference/colorContrast.md)
  will now compute contrast data for pair-wise combinations of `m1` when
  `m2` is not specified
  ([\#330](https://github.com/ncss-tech/aqp/issues/330))
- [`plotProfileDendrogram()`](https://ncss-tech.github.io/aqp/reference/plotProfileDendrogram.md)
  gets better default arguments for scaling, offset, etc.
- [`warpHorizons()`](https://ncss-tech.github.io/aqp/reference/warpHorizons.md)
  gains `scaleTo` argument for scaling profiles to specific soil depth
- [`soilColorSignature()`](https://ncss-tech.github.io/aqp/reference/soilColorSignature.md)
  changes ([\#335](https://github.com/ncss-tech/aqp/issues/335)):
  - gains generalized color specification via new arguments `color` and
    `space`
  - new argument to control development of a perceptual distance matrix:
    `perceptualDistMat = TRUE`
  - deprecated arguments `r`, `g`, `b`, `RescaleLightnessBy`, warning
    issued until the next major release
- [`electroStatics_1D()`](https://ncss-tech.github.io/aqp/reference/electroStatics_1D.md)
  now accepts vector of charge density `q` or single value (original
  implementation)
- [`estimateSoilColor()`](https://ncss-tech.github.io/aqp/reference/estimateSoilColor.md)
  transformation parameters updated
- [`spc2mpspline()`](https://ncss-tech.github.io/aqp/reference/spc2mpspline-SoilProfileCollection-method.md)
  gains ability to process multiple variables in one call. Requires
  mpspline2 (\>=0.1.9)

## aqp 2.2-1 (2025-09-16)

CRAN release: 2025-09-17

- CRAN release
- moving some vignettes to pkgdown articles
  (<https://ncss-tech.github.io/aqp/>)
- minor fixes to preparation of Munsell reference spectra, reflectance
  now constrained to \[0,1\]
- removed *extrapolated* Munsell chip spectra for values \> 9
- added (estimated) Munsell spectra for chroma 1
- added [`rp()`](https://ncss-tech.github.io/aqp/reference/rp.md)
  convenience wrapper to
  [`random_profile()`](https://ncss-tech.github.io/aqp/reference/random_profile.md)
- efficiency boost for
  [`NCSP()`](https://ncss-tech.github.io/aqp/reference/NCSP.md) via
  caching pair-wise distances
- function `unroll()` has not been used since aqp \< 2.0, it has been
  removed.

## aqp 2.2 (2025-02-14)

CRAN release: 2025-02-15

- CRAN release
- `evalGenHz()` now uses
  [`stats::cmdscale()`](https://rdrr.io/r/stats/cmdscale.html) instead
  of `MASS:isoMDS()`
- migrating a few functions from sharpshootR to aqp:
  - [`plotProfileDendrogram()`](https://ncss-tech.github.io/aqp/reference/plotProfileDendrogram.md)
  - [`aggregateColorPlot()`](https://ncss-tech.github.io/aqp/reference/aggregateColorPlot.md)
- fix for
  [`hz_segment()`](https://ncss-tech.github.io/aqp/reference/hz_segment.md)
  and [`NCSP()`](https://ncss-tech.github.io/aqp/reference/NCSP.md) with
  *data.table* `SoilProfileCollection` objects
  ([\#320](https://github.com/ncss-tech/aqp/issues/320))
- fix for
  [`generalize.hz()`](https://ncss-tech.github.io/aqp/reference/generalize.hz.md)
  to handle missing depths better and added `na.rm` argument
  ([\#321](https://github.com/ncss-tech/aqp/issues/321))
- finally dropping plyr from suggests
  ([\#157](https://github.com/ncss-tech/aqp/issues/157))
- `profile_compare()` removed, see
  [`NCSP()`](https://ncss-tech.github.io/aqp/reference/NCSP.md)

## aqp 2.1.0 (2024-10-16)

CRAN release: 2024-10-19

- CRAN release
- added Munsell values of 8.5 and 9.5 to Munsell look up table and
  (interpolated) reference spectra
  ([\#318](https://github.com/ncss-tech/aqp/issues/318))
- [`munsell2rgb()`](https://ncss-tech.github.io/aqp/reference/munsell2rgb.md)
  now safely selects the closest Munsell value and chroma to those
  available in the package LUT
- new function
  [`soilTextureColorPal()`](https://ncss-tech.github.io/aqp/reference/soilTextureColorPal.md)
  for suggesting a color palette suitable for soil texture class
- **Breaking Change**: `@sp` slot of the `SoilProfileCollection` object,
  and dependency on sp package, have been removed.
  - Any `SoilProfileCollection` objects previously written to file
    (.rda, .rds) with aqp \<2.1.x will need to be rebuilt using
    [`rebuildSPC()`](https://ncss-tech.github.io/aqp/reference/rebuildSPC.md)
    due to changes to S4 object structure
- [`estimatePSCS()`](https://ncss-tech.github.io/aqp/reference/estimatePSCS.md)
  gains argument `"lieutex"` for in lieu textures which are used in the
  new routine for identification of the particle size control section of
  organic soils
- new function
  [`collapseHz()`](https://ncss-tech.github.io/aqp/reference/collapseHz.md)
  combines and aggregates data for adjacent horizons matching a pattern
  or sharing a common ID
- new function
  [`mutate_profile_raw()`](https://ncss-tech.github.io/aqp/reference/mutate_profile.md)
  for building sets of dynamic mutate expressions. Also
  [`mutate_profile()`](https://ncss-tech.github.io/aqp/reference/mutate_profile.md)
  gains col_names argument for dynamic naming of columns.
- [`addVolumeFraction()`](https://ncss-tech.github.io/aqp/reference/addVolumeFraction.md)
  now more robust to very thin horizons x low volume fractions; also
  skips horizons without sufficient or relevant values

## aqp 2.0.4 (2024-07-30)

CRAN release: 2024-07-30

- CRAN release
- ragged bottom lines in
  [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  now adjusted as function of number of profiles and device width
- additional metadata from
  [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  saved to `last_spc_plot` in `aqp.env`

## aqp 2.0.3 (2024-04-18)

CRAN release: 2024-04-18

- CRAN release
- [`simulateColor()`](https://ncss-tech.github.io/aqp/reference/simulateColor.md)
  gains new method `mvnorm` for simulating plausible colors
  - package mvtnorm added to SUGGESTS
- performance improvements in
  [`profileInformationIndex()`](https://ncss-tech.github.io/aqp/reference/profileInformationIndex.md),
  [`dice()`](https://ncss-tech.github.io/aqp/reference/dice-SoilProfileCollection-method.md),
  [`slab()`](https://ncss-tech.github.io/aqp/reference/slab.md),
  [`spc2mpspline()`](https://ncss-tech.github.io/aqp/reference/spc2mpspline-SoilProfileCollection-method.md),
  [`fillHzGaps()`](https://ncss-tech.github.io/aqp/reference/fillHzGaps.md),
  and
  [`flagOverlappingHz()`](https://ncss-tech.github.io/aqp/reference/flagOverlappingHz.md)
- aesthetic improvements in
  [`huePositionCircle()`](https://ncss-tech.github.io/aqp/reference/huePositionCircle.md)
- new function
  [`thicknessOf()`](https://ncss-tech.github.io/aqp/reference/thicknessOf.md)
  used for calculating thickness of horizons within each profile of a
  `SoilProfileCollection` based on horizon-level logical expressions
  encoded in a function. Default behavior uses pattern matching on the
  horizon designation name.

## aqp 2.0.2 (2023-11-18)

CRAN release: 2023-11-28

- CRAN release
- bug fix / enhancements in
  [`evalMissingData()`](https://ncss-tech.github.io/aqp/reference/evalMissingData.md)
- new function
  [`col2Munsell()`](https://ncss-tech.github.io/aqp/reference/col2Munsell.md)
  generalizes and replaces
  [`rgb2munsell()`](https://ncss-tech.github.io/aqp/reference/rgb2munsell.md)
  (thanks Shawn Salley for the suggestion)
  - [`rgb2munsell()`](https://ncss-tech.github.io/aqp/reference/rgb2munsell.md)
    will be deprecated in aqp 2.1
- new function
  [`warpHorizons()`](https://ncss-tech.github.io/aqp/reference/warpHorizons.md)
  for warping horizon thickness (inflate/deflate) (thanks Shawn Salley
  for idea / inspiration)
- fixed minor bug in
  [`plotColorMixture()`](https://ncss-tech.github.io/aqp/reference/plotColorMixture.md)
  when final mixed color does not exist in spectral library
- fixed minor namespace collision in
  [`groupedProfilePlot()`](https://ncss-tech.github.io/aqp/reference/groupedProfilePlot.md)
- major updates to
  [`profileInformationIndex()`](https://ncss-tech.github.io/aqp/reference/profileInformationIndex.md)
  (vignette pending)

## aqp 2.0.1 (2023-09-03)

CRAN release: 2023-09-06

- CRAN release (CRAN check bugfix)
- new function
  [`flagOverlappingHz()`](https://ncss-tech.github.io/aqp/reference/flagOverlappingHz.md)
  for identifying horizons with perfect overlap
- [`fillHzGaps()`](https://ncss-tech.github.io/aqp/reference/fillHzGaps.md),
  [`dice()`](https://ncss-tech.github.io/aqp/reference/dice-SoilProfileCollection-method.md),
  [`slab()`](https://ncss-tech.github.io/aqp/reference/slab.md), and
  several other functions now safely handle horizons with perfect
  overlap ([\#296](https://github.com/ncss-tech/aqp/issues/296))

## aqp 2.0 (2023-08-28)

CRAN release: 2023-08-28

This is a major update to aqp that may create some issues for code
depending on specific inputs/outputs in aqp \< 1.42, particularly those
relying on
[`slice()`](https://ncss-tech.github.io/aqp/reference/slice.md),
[`slab()`](https://ncss-tech.github.io/aqp/reference/slab.md), and
`profile_compare()`.
[`slice()`](https://ncss-tech.github.io/aqp/reference/slice.md) and
`profile_compare()` are now deprecated, but will continue to work for
the rest of calendar year 2023. There are no plans to maintain these
functions beyond aqp 2.0. The new version of
[`slab()`](https://ncss-tech.github.io/aqp/reference/slab.md) is a
drop-in replacement for the previous version of the function.

Notable changes include:

- deprecation of
  [`slice()`](https://ncss-tech.github.io/aqp/reference/slice.md) in
  favor of the new, faster, more robust implementation in
  [`dice()`](https://ncss-tech.github.io/aqp/reference/dice-SoilProfileCollection-method.md)
- complete overhaul of
  [`slab()`](https://ncss-tech.github.io/aqp/reference/slab.md), with
  new arguments, faster back-end, and weighted aggregation implemented
  (finally)
- deprecation of `profile_compare()` in favor of the
  [`NCSP()`](https://ncss-tech.github.io/aqp/reference/NCSP.md)–a
  complete overhaul based on Maynard et al., 2020
  - site level attributes now handled by
    [`compareSites()`](https://ncss-tech.github.io/aqp/reference/compareSites.md)
  - variable weights now possible via argument
- [`perturb()`](https://ncss-tech.github.io/aqp/reference/perturb.md)
  and
  [`estimatePSCS()`](https://ncss-tech.github.io/aqp/reference/estimatePSCS.md)
  are now vectorized, and optimized for larger collections
- [`mixMunsell()`](https://ncss-tech.github.io/aqp/reference/mixMunsell.md)
  now uses `mixingMethod = 'exact'` by default for the simulation of
  subtractive mixtures
- `gower` package moved to SUGGESTS
- [`plotColorMixture()`](https://ncss-tech.github.io/aqp/reference/plotColorMixture.md)
  now using grid graphics functions to determine color swatch geometry
  and setting overlap detection threshold
- removal of `PMS2Munsell()` and support data
- deprecation of `coordinates()<-` and `proj4string()<-` in favor of
  `initSpatial()<-`
- removal of `rruff.sample` example XRD patterns
- [`get.ml.hz()`](https://ncss-tech.github.io/aqp/reference/get.ml.hz.md)
  no longer uses the `name` argument

Major changes to
[`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md):

- The maximum depth range of the figure is now based on `max.depth` or
  `max(x)`. This means that sketches generated with aqp 2.x will
  generally have less white space at the bottom of the figure. Make more
  room for additional annotation or visual effect by setting the desired
  depth range with the `max.depth` argument.
- now uses
  [`electroStatics_1D()`](https://ncss-tech.github.io/aqp/reference/electroStatics_1D.md)
  for fixing horizon depth label overlap, solutions are deterministic
  and almost always better
- better depth axis interval heuristics (if not specified), varying
  based on figure depth range
- depth axis adjustments via new argument `depth.axis`, logical or list
- deprecation of arguments:
  - `plot.depth.axis`: set via `depth.axis = TRUE`,
    `depth.axis = FALSE`, or customize `depth.axis = list(...)`
  - `cex.depth.axis`: set via `depth.axis = list(cex = 1)`
  - `axis.line.offset`: set via `depth.axis = list(line = -2)`

New features:

- example data, `wilson2022`
- fast prototyping of SPCs via
  [`quickSPC()`](https://ncss-tech.github.io/aqp/reference/quickSPC.md)
  and list / character templates
- re-use arguments to
  [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  via `options(.aqp.plotSPC.args = list(...))`
- coarse fragment classification via
  [`fragmentSieve()`](https://ncss-tech.github.io/aqp/reference/fragmentSieve.md)
  and
  [`fragmentClasses()`](https://ncss-tech.github.io/aqp/reference/fragmentClasses.md)
- S4 `as.data.frame(<SPC>)` as shorthand for `as(<SPC>, 'data.frame')`
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  now marks truncated profiles with a ragged bottom
- [`fixOverlap()`](https://ncss-tech.github.io/aqp/reference/fixOverlap.md)
  now has two label-placement solvers, based on 1) electrostatics and 2)
  simulated annealing
- new [depth axis
  styles](https://ncss-tech.github.io/AQP/aqp/sketches.html) in
  [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)

Incremental changes, should have no effect on previous code:

- bug fix in
  [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  when `fixLabelCollisions = TRUE`, adjustments suggested to
  [`fixOverlap()`](https://ncss-tech.github.io/aqp/reference/fixOverlap.md)
  are now scaled correctly
- [`explainPlotSPC()`](https://ncss-tech.github.io/aqp/reference/explainPlotSPC.md)
  reports label adjustment index when label collision repair is enabled
- aesthetic cleanup in
  [`explainPlotSPC()`](https://ncss-tech.github.io/aqp/reference/explainPlotSPC.md)
- [`soilColorSignature()`](https://ncss-tech.github.io/aqp/reference/soilColorSignature.md)
  gains arguments and perceptual color distances (dE00) via farver
  package
- `as(<SPC>, "data.frame")`: Replace `plyr::join()` with
  [`merge()`](https://edzer.github.io/sp/reference/merge.html)
- [`correctAWC()`](https://ncss-tech.github.io/aqp/reference/correctAWC.md):
  NA handling - return NA when frags are NA
- [`mutate_profile()`](https://ncss-tech.github.io/aqp/reference/mutate_profile.md):
  Faster (data.table-based) evaluation of profile-level expressions
  ([\#255](https://github.com/ncss-tech/aqp/issues/255))
- `profileApply`: Add support for custom
  [`lapply()`](https://rdrr.io/r/base/lapply.html)-like function
  (`APPLY.FUN`) for processing chunks
  ([\#256](https://github.com/ncss-tech/aqp/issues/256))
- Add `.interpretHorizonColor()` outputs to `last_spc_plot` in `aqp.env`
  for use in custom [`legend()`](https://rdrr.io/r/graphics/legend.html)
  ([\#254](https://github.com/ncss-tech/aqp/issues/254))
- Add `simplify` argument to
  [`SoilTextureLevels()`](https://ncss-tech.github.io/aqp/reference/SoilTextureLevels.md)
  and
  [`ssc_to_texcl()`](https://ncss-tech.github.io/aqp/reference/texture.md)
  to optionally convert to an ordered factor with maximum of 12 levels
  (rather than 21). This smaller list of classes excludes sand grain
  size variants such as fine sand, loamy coarse sand, and very fine
  sandy loam.

## aqp 1.42 (2022-04-08)

CRAN release: 2022-04-11

- CRAN release
- [`getArgillicBounds()`](https://ncss-tech.github.io/aqp/reference/getArgillicBounds.md),
  [`getCambicBounds()`](https://ncss-tech.github.io/aqp/reference/getCambicBounds.md),
  [`mollic.thickness.requirement()`](https://ncss-tech.github.io/aqp/reference/mollic.thickness.requirement.md),
  [`getSurfaceHorizonDepth()`](https://ncss-tech.github.io/aqp/reference/getSurfaceHorizonDepth.md)
  and related functions have been optimized and now work on
  SoilProfileCollection objects with length \> 1
- Added
  [`reduceSPC()`](https://ncss-tech.github.io/aqp/reference/reduceSPC.md)
  function for selecting a subset of minimal plus additional specified
  columns from a SoilProfileCollection
- Added new “k-keyword” `.NHZ` for use with `SoilProfileCollection` `[`
  method
  - `object[,,.NHZ]` returns a vector with the number of horizons in
    each profile
- proper identification and conversion of Munsell value == 2.5
- interpolated reference spectra for Munsell value == 2.5
- neutral color chips in the Munsell look-up table are now based on
  direct measurement vs. estimation

## aqp 1.41 (2022-02-11)

CRAN release: 2022-02-11

- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  gains new arguments for controlling horizon depth labels
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  gains horizon depth annotation collision fixes
  (<https://github.com/ncss-tech/aqp/issues/240>)
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  minor bugfix for cases when `n != length(x)`
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  important change! `y.offset` is now automatically re-ordered by
  `plot.order`
- bugfix for R 4.2, related to named arguments passed to
  `base::aggregate` (thanks AGB)
- [`depthOf()`](https://ncss-tech.github.io/aqp/reference/depthOf.md)
  and related functions: better handling of `NA` results from `FUN`

## aqp 1.40 (2022-01-04)

CRAN release: 2022-01-04

- CRAN release
- fixed small bug in
  [`panel.depth_function()`](https://ncss-tech.github.io/aqp/reference/panel.depth_function.md)
  that affected plotting of grouped data, created by
  [`slab()`](https://ncss-tech.github.io/aqp/reference/slab.md)
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  now uses variable (vertical) text alignment for horizon depth labels
- new function
  [`profileInformationIndex()`](https://ncss-tech.github.io/aqp/reference/profileInformationIndex.md)
- [`estimateSoilDepth()`](https://ncss-tech.github.io/aqp/reference/estimateSoilDepth.md)
  now requires a valid horizon designation (no longer attempts a guess)
- {aqp} no longer masks {dplyr} verbs: `group_by()`,
  [`summarize()`](https://ncss-tech.github.io/aqp/reference/summarizeSPC.md),
  [`mutate()`](https://ncss-tech.github.io/aqp/reference/transform.md)
- removed (deprecated) `f.noise()` and `resample.twotheta()`: use
  {powdR} package instead
- new functions:
  [`texture_to_texmod()`](https://ncss-tech.github.io/aqp/reference/texture.md)
  and
  [`fragvol_to_texmod()`](https://ncss-tech.github.io/aqp/reference/texture.md)
  c/o [@smroecker](https://github.com/smroecker)
- faster, more robust version of
  [`slice()`](https://ncss-tech.github.io/aqp/reference/slice.md)
  implemented as
  [`dice()`](https://ncss-tech.github.io/aqp/reference/dice-SoilProfileCollection-method.md)

## aqp 1.32 (2021-09-28)

CRAN release: 2021-09-29

- [`colorChart()`](https://ncss-tech.github.io/aqp/reference/colorChart.md)
  can now show neutral hues in a skinny panel
- updates to
  [`colorContrast()`](https://ncss-tech.github.io/aqp/reference/colorContrast.md),
  [`parseMunsell()`](https://ncss-tech.github.io/aqp/reference/parseMunsell.md),
  and
  [`huePosition()`](https://ncss-tech.github.io/aqp/reference/huePosition.md)
  to work properly with neutral hues
- [`huePosition()`](https://ncss-tech.github.io/aqp/reference/huePosition.md)
  gains new arguments and functionality: `origin` and `direction`
- new function
  [`huePositionCircle()`](https://ncss-tech.github.io/aqp/reference/huePositionCircle.md)
  for helping visualize differences in Munsell hue on the unit circle
- `plotSPC` defaults change:
  - `width = 0.25`: slightly wider profile sketches
  - `name = hzdesgnname(x)`: use metadata if present, no longer
    guessing. This may cause your figures to “lose” previously guessed
    horizon names, specify with `name = 'column name'` or set metadata
    with `hzdesgnname(x) <- 'hzname'`

## aqp 1.31 (2021-08-19)

CRAN release: 2021-08-19

- CRAN release
- bug fix in
  [`checkHzDepthLogic()`](https://ncss-tech.github.io/aqp/reference/checkHzDepthLogic.md)
  when `byhz = TRUE`
- new function
  [`simulateColor()`](https://ncss-tech.github.io/aqp/reference/simulateColor.md)
  for simulation of reasonable colors
- new function
  [`colorChart()`](https://ncss-tech.github.io/aqp/reference/colorChart.md)
  for [graphical depiction of Munsell chip frequency by
  group](https://ncss-tech.github.io/AQP/aqp/investigating-soil-color.html#Color_Book_Style_Presentation)

## aqp 1.30 (2021-07-14)

CRAN release: 2021-07-27

- `unique` method for `SoilProfileCollection` objects now returns a
  `SoilProfileCollection` by default
  - this may break existing code! use the new argument `SPC = FALSE` for
    previous behavior (<https://github.com/ncss-tech/aqp/issues/159>)
- [`aggregateColor()`](https://ncss-tech.github.io/aqp/reference/aggregateColor.md)
  now uses `mixMunsell` for the estimation of soil color mixtures
- [`plotColorMixture()`](https://ncss-tech.github.io/aqp/reference/plotColorMixture.md)
  will respect “names” attribute of colors-to-mix, without erroneous
  alpha-sorting
- [`parseMunsell()`](https://ncss-tech.github.io/aqp/reference/parseMunsell.md)
  now more robust and faster, c/o P. Roudier
- `mixMunsell`:
  - new method `exact` for direct conversion of mixture spectra to sRGB
    or closest Munsell chip (via
    [`spec2Munsell()`](https://ncss-tech.github.io/aqp/reference/spec2Munsell.md))
- new convenience function `PMS2Munsell()` for converting PMS codes -\>
  closest Munsell chip (<https://github.com/ncss-tech/aqp/issues/124>)
- [`glom()`](https://ncss-tech.github.io/aqp/reference/glom.md) `z1` and
  `z2` arguments vectorized to allow for profile-specific intervals
  - `z1` and `z2` support non-standard evaluation based on column names
    in `siteNames(p)`, and also can take character vector (length 1)
    with column names in `siteNames(p)`
- [`depthOf()`](https://ncss-tech.github.io/aqp/reference/depthOf.md),
  [`minDepthOf()`](https://ncss-tech.github.io/aqp/reference/depthOf.md),
  [`maxDepthOf()`](https://ncss-tech.github.io/aqp/reference/depthOf.md),
  [`getSurfaceHorizonDepth()`](https://ncss-tech.github.io/aqp/reference/getSurfaceHorizonDepth.md),
  [`getMineralSoilSurfaceDepth()`](https://ncss-tech.github.io/aqp/reference/getSurfaceHorizonDepth.md),
  [`getPlowLayerDepth()`](https://ncss-tech.github.io/aqp/reference/getSurfaceHorizonDepth.md)
  can now be applied to multiple profiles.
  - If the input `SoilProfileCollection` has more than one profile then
    result is a `data.frame` containing profile ID, top or bottom
    depths, horizon designation and pattern

## aqp 1.29 (2021-04-05)

CRAN release: 2021-04-07

- CRAN release
- Several `SoilProfileCollection` methods that conflict with {dplyr}
  1.0+ have been deprecated:
  - `filter`, `mutate`, `group_by`, `summarize`
  - New overloaded {base} names:
    - {base}-like syntax: “filter” -\> `subset`, “mutate” -\>
      `transform`, “combine” -\> `c`
  - New unique {aqp}/SoilProfileCollection aliases:
    - `*SPC` syntax: `filterSPC`, `mutateSPC`, `groupSPC`,
      `summarizeSPC`
  - Be aware `dplyr::combine` (deprecated in {dplyr} 0.7) still
    conflicts
- [`aqp::union()`](https://rdrr.io/r/base/sets.html), previously
  deprecated, has been removed from namespace
  - Use
    [`c()`](https://ncss-tech.github.io/aqp/reference/combine-SoilProfileCollection-method.md)
    or
    [`combine()`](https://ncss-tech.github.io/aqp/reference/combine-SoilProfileCollection-method.md)
    for `SoilProfileCollection` input
  - Use[`combine()`](https://ncss-tech.github.io/aqp/reference/combine-SoilProfileCollection-method.md)
    or
    [`pbindlist()`](https://ncss-tech.github.io/aqp/reference/pbindlist.md)
    for `list` input
- Methods that used {rlang} for non-standard evaluation now use {base}
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  gains vectorized `y.offset` support (demonstrated in:
  [http://ncss-tech.github.io/AQP/aqp/genhz-distance-eval.html](http://ncss-tech.github.io/AQP/aqp/genhz-distance-eval.md))
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  gains argument `shrink.thin` for shrinking horizon designation labels
  when horizons are thin
- new function
  [`alignTransect()`](https://ncss-tech.github.io/aqp/reference/alignTransect.md)
  for simplifying relative positioning of profile sketches
- [`plotMultipleSPC()`](https://ncss-tech.github.io/aqp/reference/plotMultipleSPC.md)
  gains ability to automatically merge thematic legends
- `coordinates<-` will check formula terms (*unique* coordinates) in the
  `@horizons` slot, if needed.
- new function
  [`spec2Munsell()`](https://ncss-tech.github.io/aqp/reference/spec2Munsell.md)
  for converting reflectance spectra into sRGB coordinates or closest
  Munsell chip
- `mixMunsell`:
  - new `mixingMethod` argument for selecting several mixing strategies
  - suggestions on interpreting spectral distances, message printed when
    greater than reasonable threshold
- minor bug-fix in `panel.depth_function` when plotting grouped
  step-functions

## aqp 1.28 (2021-03-02)

- optimization of SoilProfileCollection `[,j]`-index extraction using
  {data.table}
- introduction of `.LAST`, `.FIRST` and `.HZID` SoilProfileCollection
  “k-keywords”
- [`perturb()`](https://ncss-tech.github.io/aqp/reference/perturb.md) is
  the new generalized replacement for
  [`sim()`](https://ncss-tech.github.io/aqp/reference/sim.md) and
  [`permute_profile()`](https://ncss-tech.github.io/aqp/reference/perturb.md)
- [`checkHzDepthLogic()`](https://ncss-tech.github.io/aqp/reference/checkHzDepthLogic.md)
  now has a `byhz` argument for checking logic by *horizon* rather than
  profile
- `fillHzGaps` now has `to_top` and `to_bottom` arguments for filling
  above shallowest top / deepest bottom by profile
- [`fixOverlap()`](https://ncss-tech.github.io/aqp/reference/fixOverlap.md)
  more flexible and will usually settle on a solution in fewer
  iterations:
  - [`overlapMetrics()`](https://ncss-tech.github.io/aqp/reference/overlapMetrics.md)
    instead of
    [`findOverlap()`](https://ncss-tech.github.io/aqp/reference/overlapMetrics.md)
    for part of objective function
  - cooling schedule is now fully adjustable via `T0` and `k` arguments
- `alignTransect` helper function for computing relative positions and
  ordering vector supplied to `plotSPC`
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  automatically converts `logical` data supplied to `color` argument
  into `factor`
- [`glom()`](https://ncss-tech.github.io/aqp/reference/glom.md) is now
  vectorized over profiles
- `estimateAWC` introduced for testing lookup table estimation of
  available water capacity (AWC) of fine-earth fraction
- `correctAWC` introduced for testing corrections of AWC estimates for
  rock fragment and salts

## aqp 1.27 (2021-01-22)

CRAN release: 2021-01-26

- `fillHzGaps`: new function for fixing horizon depth topological errors
  and padding top/bottom of profiles with placeholder (empty) horizons
- `mixMunsell` now relies on suggested package {gower} for 5-10x speed
  bump
- {aqp} no longer imports from {reshape} (less one dependency), all
  transformations from wide\<-\>long are done via {data.table}
- methods from {data.table} are now imported by {aqp} (new dependency)
- Major overhaul of
  [`plotColorQuantiles()`](https://ncss-tech.github.io/aqp/reference/plotColorQuantiles.md),
  now using {lattice} graphics
- New dataset `equivalent_munsell` and method `equivalentMunsellChips`
  for “equivalent” Munsell chips lookup list based on all pairwise dE00
  contrasts for integer “chips” in {aqp} `munsell` data set
- Argillic critical clay contents `crit.clay.argillic` rounded to whole
  numbers per NSSH Part 614, subpart B, sections 614.13 and 614.14

## aqp 1.26 (2020-11-18)

- `mutate_profile` uses `data.table::rbindlist(fill=TRUE)` to combine
  site- and horizon-level transformations
- updates to horizon boundary encoding functions
  (`hzTopographyCodeToOffset`, `hzTopographyCodeToLineType`,
  `hzDistinctnessCodeToOffset`)
- new function `L1_profiles` computes multivariate (L1) medians, compare
  to marginal medians via `slab`
- `plotSPC` updates:
  - argument named changes: `hz.boundary.lty` is a horizon-level
    attribute that contains line type codes
  - `hz.topography.offset` a horizon-level attribute that contains
    representative offsets that encode horizon boundary topography
  - `plotSPC` now encodes `hz.topography.offset` using a vertical “bump”
    (chevron)
- `addBracket` can now accept multiple bracket annotations per profile

## aqp 1.25 (2020-10-15)

CRAN release: 2020-10-19

- CRAN release
- new lookup table `pms.munsell.lut` for converting Pantone spot color
  codes to (closest) Munsell chip
- new function `duplicate` will makes copies of profiles within a
  `SoilProfileCollection`
- new example data `us.state.soils`: 50 state soils + PR and VI soils
- simulate subtractive mixtures of Munsell colors with `mixMunsell`
  - see companion function `plotColorMixture` for visualization of
    spectra / mixture
- complete overhaul of `textureTriangleSummary`:
  - uses `soiltexture` package for visualization (`plotrix`
    implementation dropped)
  - argument names changes (! may break old code, sorry)
  - dropped simulation via `sim = TRUE` argument, see
    `bootstrapSoilTexture` for a better approach
- new function `bootstrapSoilTexture` for simulating realistic
  sand/silt/clay compositions
- `combine` replaces/expands
  [`aqp::union`](https://rdrr.io/pkg/data.table/man/setops.html) due to
  conflicts with [`base::union`](https://rdrr.io/r/base/sets.html)
- `split` receives some upgrades to the S4 definition to increase parity
  with `split.default`
- `filter` is now an alias for new method `subset`, which mirrors
  [`base::subset`](https://rdrr.io/r/base/subset.html)

## aqp 1.24 (2020-08-31)

- `estimateSoilDepth` **loses** `top` and `bottom` arguments, these are
  automatically extracted
- two new SoilProfileCollection wrapper methods: `munsell2SPC`,
  `spc2mpspline`
- add `returnData` argument to `contrastChart`
- improvements to `glom(..., invert=TRUE)`, `glomApply`, and better
  tests
- new wrapper method around `glomApply`:
  [`aqp::trunc`](https://rdrr.io/r/base/Round.html) for cases when top
  and bottom depth interval is the same for all profiles in a
  *SoilProfileCollection*
- fix for routing of `NULL` through `$<-` and `horizons<-` or `site<-`
  (<https://github.com/ncss-tech/aqp/issues/163>)
- fix handling of missing metadata in (old) serialized
  *SoilProfileCollection* objects
- fix for promotion of `data.table` with character vector (not formula)
  interface

## aqp 1.23 (2020-07-14)

- enhanced *SoilProfileCollection* object validity checks via S4; new
  method `spc_in_sync` (<https://github.com/ncss-tech/aqp/pull/152>)
- optimization of `[` subset method and optional use of `data.table`
  (<https://github.com/ncss-tech/aqp/pull/155>)
- `depths<-` has been optimized and minimally validates input data
- default horizon ID (`hzID`) is now a `character` data type
- [`aqp::union`](https://rdrr.io/pkg/data.table/man/setops.html) uses
  `depths<-` internally; explicitly enforcing profile ID + top depth
  order in horizon data is safer but results in different ordering if
  `union`-ing IDs that “intermingle” (need to be re-sorted).
- new experimental method is `permute_profile`; similar to `sim` but for
  boundaries. The interface to this function is likely to change/be
  expanded.
- added `segment` c/o [@smroecker](https://github.com/smroecker)
- fix for unit-length and zero-length legends in `plotSPC`
- fix for `plot` generic to show
  [`aqp::plot`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  in
  [`?plot`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)

## aqp 1.22 (2020-06-24)

- basic support for promotion of `tbl_df` and `data.table` to
  *SoilProfileCollection*
- new method `aqp_df_class` to determine class name in use in a
  *SoilProfileCollection* object
- `plotSPC` upgrades (<https://github.com/ncss-tech/aqp/pull/146>)
- new methods related to mollic epipedon:
  `mollic.thickness.requirement`, `hasDarkColors`
- new `estimateSoilDepth`-like methods for depth to multiple features
  via pattern matching: `depthOf`, `minDepthOf`, `maxDepthOf`
- soil texture helper functions (`ssc_to_texcl`, `texcl_to_ssc`,
  `texmod_to_fragvoltot`, `texture_to_taxpartsize`)
- optimization of `[i,]` `[,j]` subset methods for *data.frame*-based
  slots (<https://github.com/ncss-tech/aqp/issues/135>)
- new verbs: `mutate`, `mutate_profile`
  (<https://github.com/ncss-tech/aqp/issues/118>)
- ROSETTA centroids and water retention by texture class
  (<https://github.com/ncss-tech/aqp/issues/131>)
- fix for `getSurfaceHorizonDepth` with buried horizons / non-contiguous
  instances of matching horizons
  (<https://github.com/ncss-tech/aqp/issues/132>)
- fix for default `plotSPC` with small number of profiles
  ((<https://github.com/ncss-tech/aqp/issues/128>)
- remove implicit conversion to SpatialPointsDataFrame with unit-length
  `[` j-index subset ((<https://github.com/ncss-tech/aqp/issues/125>)
- fix in slab when `slab.structure[2] > max(x)`

## aqp 1.19.01 (2020-02-07)

- proof of concept for tidy SoilProfileCollection subsetting
- define `[[` subsetting method; an “ambivalent” accessor for site- or
  horizon-level properties
- new subset verbs `grepSPC`, `filter`, `subApply` for use in
  `%>%`-lines

## aqp 1.19 (2020-01-22)

CRAN release: 2020-01-24

- CRAN release
- new functions:
  [`hzDesgn()`](https://ncss-tech.github.io/aqp/reference/hzDesgn.md),
  get horizon designations from a SPC
- new functions:
  [`hzdesgnname()`](https://ncss-tech.github.io/aqp/reference/hzdesgnname.md)/`hzdesgnname()<-`
  and
  [`hztexclname()`](https://ncss-tech.github.io/aqp/reference/hztexclname.md)/`hztexclname()<-`
  get/set column containing horizon designations and texture classes
- better error/logic handling for
  [`glom()`](https://ncss-tech.github.io/aqp/reference/glom.md)

## aqp 1.18.5 (2020-01-21)

- [`profileApply()`](https://ncss-tech.github.io/aqp/reference/profileApply.md)
  enhancement for large `SoilProfileCollection` objects
  (<https://github.com/ncss-tech/aqp/issues/112>)
- add
  [`profileApply()`](https://ncss-tech.github.io/aqp/reference/profileApply.md)
  `frameify` argument for `data.frame` output
  (<https://github.com/ncss-tech/aqp/issues/111>)
- [`checkHzDepthLogic()`](https://ncss-tech.github.io/aqp/reference/checkHzDepthLogic.md)
  replaces `test_hz_logic()`
- thanks to [farver \>=
  2.0.3](https://CRAN.R-project.org/package=farver),
  [`rgb2munsell()`](https://ncss-tech.github.io/aqp/reference/rgb2munsell.md)
  and
  [`colorQuantiles()`](https://ncss-tech.github.io/aqp/reference/colorQuantiles.md)
  now uses the CIE2000 distance metric for color comparison

## aqp 1.18.4 (2020-01-06)

- bug fix (rare) when setting / replacing horizon attributes
  (<https://github.com/ncss-tech/aqp/issues/105>)
- bug fix in `colorQuantiles` until `farver` 2.0.2 is available on CRAN
- `SoilProfileCollection` object gains new slot: `@restrictions`, fix
  old objects with
  [`rebuildSPC()`](https://ncss-tech.github.io/aqp/reference/rebuildSPC.md)

## aqp 1.18.3 (2019-12-19)

- [`evalMissingData()`](https://ncss-tech.github.io/aqp/reference/evalMissingData.md)
  gets new argument for relative vs. absolute evaluation of missing data
- [`horizonColorIndices()`](https://ncss-tech.github.io/aqp/reference/horizonColorIndices.md),
  [`harden.rubification()`](https://ncss-tech.github.io/aqp/reference/harden.rubification.md),
  [`harden.melanization()`](https://ncss-tech.github.io/aqp/reference/harden.melanization.md),
  [`thompson.bell.darkness()`](https://ncss-tech.github.io/aqp/reference/thompson.bell.darkness.md)
  and associated functions in soilColorIndices.R
- fix for <https://github.com/ncss-tech/aqp/issues/44>
- fix for <https://github.com/ncss-tech/aqp/issues/66>
- new example data: `rowley2019`
- dropped some dependencies

## aqp 1.17.10 (2019-10-30)

- removing imported functions from `Hmisc` (`hdquantile`), loading `aqp`
  is now much faster
  - [`slab()`](https://ncss-tech.github.io/aqp/reference/slab.md) now
    uses [`stats::quantile()`](https://rdrr.io/r/stats/quantile.html) as
    the default slab function
  - details at: <https://github.com/ncss-tech/aqp/issues/79>
  - previous behavior of
    [`slab()`](https://ncss-tech.github.io/aqp/reference/slab.md) can be
    activated via argument: `slab.fun = aqp:::.slab.fun.numeric.HD`

## aqp 1.17.08 (2019-10-03)

- [`generalize.hz()`](https://ncss-tech.github.io/aqp/reference/generalize.hz.md)
  gets a argument for passing additional arguments to
  [`grep()`](https://rdrr.io/r/base/grep.html), e.g. `perl=TRUE`
- [`addVolumeFraction()`](https://ncss-tech.github.io/aqp/reference/addVolumeFraction.md)
  can now accept a vector of colors, as many as number of horizons
- new sample data: `jacobs2000`, pending documentation
- [`aggregateColor()`](https://ncss-tech.github.io/aqp/reference/aggregateColor.md)
  faster and more accurate, using delta-E00 for quantized colors c/o
  {farver} (see <https://github.com/ncss-tech/aqp/issues/98>)
- new functions
  [`contrastChart()`](https://ncss-tech.github.io/aqp/reference/contrastChart.md)
  and
  [`soilPalette()`](https://ncss-tech.github.io/aqp/reference/soilPalette.md)
- aqp 1.18 scheduled for next CRAN release

## aqp 1.17.06 (2019-07-15)

- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  gains a new argument for relative positioning: `relative.pos`
- relative positioning helper function:
  [`fixOverlap()`](https://ncss-tech.github.io/aqp/reference/fixOverlap.md),
  see manual page for examples
- [`explainPlotSPC()`](https://ncss-tech.github.io/aqp/reference/explainPlotSPC.md),
  [`addDiagnosticBracket()`](https://ncss-tech.github.io/aqp/reference/addDiagnosticBracket.md),
  and
  [`addVolumeFraction()`](https://ncss-tech.github.io/aqp/reference/addVolumeFraction.md)
  updated accordingly

## aqp 1.17.05 (2019-05-18)

- new functions colorContrast(), contrastClass(), and huePosition()

## aqp 1.17.02 (2019-03-15)

- fixed nasty bug in \[-indexing when SPC contains a single profile
  (<https://github.com/ncss-tech/aqp/issues/85>)
- new function validSpatialData() to test for place-holder contents of
  [@sp](https://github.com/sp)
- rebuildSPC() will now correct invalid, place-holder SpatialPoints in
  [@sp](https://github.com/sp)

## aqp 1.17.01 (2019-02-07)

- new version number system
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  will now attempt to create multi-row legends when using a factor \>
  n.legend levels
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  will now generate \> 10 colors for legends associated with a factor
  (<https://github.com/ncss-tech/aqp/issues/9>)
- [`munsell2rgb()`](https://ncss-tech.github.io/aqp/reference/munsell2rgb.md)
  will now return CIE LAB coordinates if requested
  (<https://github.com/ncss-tech/aqp/issues/69>)

## aqp 1.17 (2018-12-28)

CRAN release: 2019-01-03

- CRAN release
- [`aggregateColor()`](https://ncss-tech.github.io/aqp/reference/aggregateColor.md)
  gets a new feature, similar colors can be grouped via cluster::pam()
- new functions:
  [`previewColors()`](https://ncss-tech.github.io/aqp/reference/previewColors.md),
  [`colorQuantiles()`](https://ncss-tech.github.io/aqp/reference/colorQuantiles.md),
  [`plotColorQuantiles()`](https://ncss-tech.github.io/aqp/reference/plotColorQuantiles.md)
- new function: `horizonDepths()<-`, edit top/bottom names after SPC
  init
- new function: `profile_id()<-`, edit profile IDs after init; be
  careful!
- new functions:
  [`hzID()`](https://ncss-tech.github.io/aqp/reference/hzID.md) and
  `hzID()<-`, get/set unique horizon IDs
- new functions:
  [`hzidname()`](https://ncss-tech.github.io/aqp/reference/hzidname.md)
  and `hzidname()<-`, get/set column containing unique horizon IDs
- `rbind.SoilProfileCollection()` has been deprecated in favor of
  [`union()`](https://rdrr.io/r/base/sets.html), gains new
  functionality: <https://github.com/ncss-tech/aqp/issues/71>
- bug fixes in sanity checks within `horizonNames()<-`
- **!!! SoilProfileCollection internal structure has changed:
  <https://github.com/ncss-tech/aqp/issues/74>**
- see release notes for more:
  <https://github.com/ncss-tech/aqp/releases/tag/v1.17>

## aqp 1.16-6 (2018-12-12)

- partial bug fix in test_hz_logic() related to missing top AND bottom
  depths, needs work: <https://github.com/ncss-tech/aqp/issues/65>

## aqp 1.16-5 (2018-11-21)

- moved `explainPlotSPC` from SPC tutorial to
  [`aqp::explainPlotSPC()`](https://ncss-tech.github.io/aqp/reference/explainPlotSPC.md)
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  is a little better at estimating “extra” vertical / horizontal space,
  still needs work (<https://github.com/ncss-tech/aqp/issues/62>)

## aqp 1.16-2 (2018-05-22)

- fixing [\#53](https://github.com/ncss-tech/aqp/issues/53) and
  [\#54](https://github.com/ncss-tech/aqp/issues/54)
- bug fix for too many decimal places in legend classes (floating point
  -\> character issue)
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  gets a new argument, `n.legend`: approximate number of classes

## aqp 1.15.5 (2018-03-14)

- enhancement to
  [`aggregateColor()`](https://ncss-tech.github.io/aqp/reference/aggregateColor.md)
  for cases when horizon depths are missing or top/bottom logic flipped

## aqp 1.15.4 (2018-01-29)

- bug fix for
  [`addVolumeFraction()`](https://ncss-tech.github.io/aqp/reference/addVolumeFraction.md)
  when fragment volume \> 100%

## aqp 1.15.3 (2018-01-24)

- added a new argument to
  [`addDiagnosticBracket()`](https://ncss-tech.github.io/aqp/reference/addDiagnosticBracket.md)
  allowing for specification of column containing diagnostic feature
  kind
- [`addBracket()`](https://ncss-tech.github.io/aqp/reference/addBracket.md)
  now requires a data.frame with plotting details, see manual page

## aqp 1.15.2 (2017-11-30)

- added
  [`shannonEntropy()`](https://ncss-tech.github.io/aqp/reference/shannonEntropy.md),
  [`confusionIndex()`](https://ncss-tech.github.io/aqp/reference/confusionIndex.md),
  and
  [`brierScore()`](https://ncss-tech.github.io/aqp/reference/brierScore.md)
- bug fix in
  [`get.ml.hz()`](https://ncss-tech.github.io/aqp/reference/get.ml.hz.md)
  for horizon names that start with number or punctuation
- [`get.ml.hz()`](https://ncss-tech.github.io/aqp/reference/get.ml.hz.md)
  now uses internal aqp functions for Shannon entropy and Brier scores

## aqp 1.15 (2017-11-11)

CRAN release: 2017-11-12

- push to CRAN, getting ready for aqp 2.0

## aqp 1.14 (2017-09-19)

- [`missingDataGrid()`](https://ncss-tech.github.io/aqp/reference/missingDataGrid.md)
  relaxing
  [`slice()`](https://ncss-tech.github.io/aqp/reference/slice.md) with
  `strict=FALSE`

## aqp 1.12 (2017-07-05)

- CIELAB colors are now in the `munsell` look-up table

## aqp 1.12 (2017-07-05)

- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  now able to deal with missing horizon data (thanks Stephen R.)
- this is likely the last release before aqp 2.0

## aqp 1.11 (2017-06-13)

- [`rgb2munsell()`](https://ncss-tech.github.io/aqp/reference/rgb2munsell.md)
  now uses CIELAB colorspace for lookup, results are *more accurate* as
  compared to using sRGB colorspace

## aqp 1.10-4 (2017-05-02)

- `texture.triangle.low.rv.high()` renamed to
  [`textureTriangleSummary()`](https://ncss-tech.github.io/aqp/reference/textureTriangleSummary.md).
  The old name still works, but a message is issued
- new argument to
  [`textureTriangleSummary()`](https://ncss-tech.github.io/aqp/reference/textureTriangleSummary.md)
  `texture.names`: for toggling texture class names
- minor bug fix in `textureTriangleSummary(..., sim=TRUE)`, previous
  simulated compositional data was not correct because the stats::var()
  was being used vs. compositions::var.acomp(). the variance /
  covariance values were 2-5x too small.
- new function
  [`tauW()`](https://ncss-tech.github.io/aqp/reference/tauW.md), added
  by D.G. Rossiter: see manual page for references

## aqp 1.10 (2017-01-05)

CRAN release: 2017-01-06

- fixed major bug (<https://github.com/ncss-tech/aqp/issues/23>) related
  to editing horizon-level attributes after `rbind`-ing

## aqp 1.9.13 (2016-10-20)

- new dataset `soil_minerals` with some common soil mineral colors
  source:
  <http://www.nrcs.usda.gov/wps/portal/nrcs/detail/soils/edu/?cid=nrcs142p2_054286>
- added clarification to Munsell color conversion: changed “RGB” to
  “sRGB”.

## aqp 1.9.10 (2016-07-01)

CRAN release: 2016-07-08

- new function for estimating the closest Munsell chip:
  [`getClosestMunsellChip()`](https://ncss-tech.github.io/aqp/reference/getClosestMunsellChip.md)
- new example data set (`sp6`) based on
  <http://www.sciencedirect.com/science/article/pii/S0016706111001972>

## aqp 1.9.8 (2016-03-07)

- [`munsell2rgb()`](https://ncss-tech.github.io/aqp/reference/munsell2rgb.md)
  can now accommodate neutral hues (N), and values of “2.5”, see manual
  page for details

## aqp 1.9.7 (2016-02-25)

- new function:
  [`soilColorSignature()`](https://ncss-tech.github.io/aqp/reference/soilColorSignature.md),
  see manual page
- new function:
  [`parseMunsell()`](https://ncss-tech.github.io/aqp/reference/parseMunsell.md)
  for converting strings of ‘10YR 2/2’ into R colors or RGB triplets
  - this is a convenience function that calls `munsell2rgb` on parsed
    strings of full Munsell notation

## aqp 1.9.6 (2016-02-23)

- minor changes to `profile_compare()`, getting ready for a complete
  overhaul to this function
- new function:
  [`evalMissingData()`](https://ncss-tech.github.io/aqp/reference/evalMissingData.md),
  see manual page

## aqp 1.9.5 (2015-12-28)

- documentation for new transition probability functions, see
  ?hzTransitionProbabilities for details

## aqp 1.9.4 (2015-12-22)

- better checking for other places where the bug fixed in
  rbind.SoilProfileCollection (aqp 1.9.3) could occur
- new functions: `genhzTableToAdjMat`, `hzTransitionProbabilities`

## aqp 1.9.3 (2015-12-18)

CRAN release: 2015-12-19

- fixed a nasty bug in `rbind.SoilProfileCollection()` related to object
  re-ordering
  - in aqp \< 1.9.3: there was a chance than `profile_id(x)` and
    `site(x)[[idname(x)]])` would not match
  - bugs like this will no longer be a possibility after aqp 2.0, new
    SPC object structure planned

## aqp 1.9.1 (2015-11-18)

- [`groupedProfilePlot()`](https://ncss-tech.github.io/aqp/reference/groupedProfilePlot.md)
  gains some new arguments and better documentation (see manual page)
- `plot.SoilProfileCollection` gains argument: `default.color` (see
  manual page)

## aqp 1.9 (2015-08-26)

- added neutral colors to
  [`munsell2rgb()`](https://ncss-tech.github.io/aqp/reference/munsell2rgb.md)
- new function
  [`guessGenHzLevels()`](https://ncss-tech.github.io/aqp/reference/guessGenHzLevels.md)
- new function
  [`aggregateColor()`](https://ncss-tech.github.io/aqp/reference/aggregateColor.md)
  and associated helper function `sharpshootR::aggregateColorPlot()`
- more code clean-up and fixes in examples to make
  `R CMD check --as-cran` happy
- fixed some ancient examples in the
  [`profileApply()`](https://ncss-tech.github.io/aqp/reference/profileApply.md)
  manual page

## aqp 1.8-5 (2015-04-17)

- bug fixes and documentation updates
- [`digest::digest`](https://eddelbuettel.github.io/digest/man/digest.html)
  is now imported by default
- better documentation for unique-method of `SoilProfileCollection`
  objects

## aqp 1.8-3 (2015-03-02)

- updated documentation
- plotSPC gets a new argument: `x.idx.offset`: allows for plotting of
  multiple SPC objects within the same figure, see examples
- plotSCP gets a new argument: `plot.depth.axis`: enable / disable depth
  axis, useful for multi-collection plots
- new function: `profileGroupLabels`: simple annotation for groups of
  profiles within a profile sketch, see manual page for examples
- new function: `plotMultipleSPC`: plot several SPC objects on the same
  axis, see manual page for examples

## aqp 1.7-11 (2015-01-30)

- fixed bugs in `addBrackets()`,
  [`panel.depth_function()`](https://ncss-tech.github.io/aqp/reference/panel.depth_function.md),
  and
  [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
- new arguments to `addBrackets()` allow for annotation of brackets

## aqp 1.7-10 (2015-01-15)

- names() method for SoilProfileCollection objects returns a
  concatenated vector of horizon + site names
- siteNames() and horizonNames() can now be used to extract from
  SoilProfileCollection
- siteNames\<- and horizonNames\<- can now be used to change names;
  experimental!
- note: internal structure of SoilProfileCollection objects will be
  changing soon!!!

## aqp 1.7-8 (2014-12-08)

- texture.triangle.low.rv.high(): new arguments, likely breaking
  previous usage when method=‘closest’, see manual page for details

## aqp 1.7-7 (2014-11-06)

CRAN release: 2014-11-13

- bug fix c/o Jose Padarian: SPC objects now understand logical indexing
  rules
- removed `spatial_subset()`: this functionality can be accomplished
  outside of AQP and removes dependency on rgeos package

## aqp 1.7-6 (2014-09-26)

- bug fix c/o Jos? Padarian: when promoting coordinates from
  [@site](https://github.com/site), drop=FALSE is required to prevent a
  single remaining attribute from being down-graded to a vector– thanks!
- get.ml.hz() now returns a “pseudo” Brier Score, using the most-likely
  horizon label as the “correct” value
- new function rgb2munsell()
- new function estimateSoilDepth()
- new function getSoilDepthClass()
- new documentation / tutorials

## aqp 1.6-4 (2014-02-14)

- When applied to a single categorical variable, the results from slab()
  now contain an attribute ‘original.levels’ that contains the original
  factor levels. This is important because when casting from long-\>wide
  format, illegal column names are scrubbed by make.names(). This
  process would convert horizon designations like ‘2Bt’ into ‘X2Bt’. You
  can recover the original horizon names via
  `attr(x, 'original.levels')`.

## aqp 1.6-3 (2014-02-04)

- plotSPC() has a new argument: `label`, used to set site-level
  attribute containing profile labels

## aqp 1.6-2 (2014-01-10)

- plotSPC() now registers plotting parameters in the environment
  `aqp.env`
- new function addVolumeFraction() for annotating profile plots with
  volumetric information (e.g. rock fragment volume)

## aqp 1.6-1 (2013-12-31)

- plotSPC() attempts to guess which column contains horizon designations
- plotSPC() can now color horizons based on continuous soil properties
  (e.g. clay content)

## aqp 1.6 (2013-12-11)

CRAN release: 2013-12-17

- rbind.SoilProfileCollection() now re-orders data according to the new
  set of profile IDs
  - this fixes several problems associated with assumptions in
    profile_compare()
- profile_compare() will be re-written soon to work natively with SPC
  objects

## aqp 1.5-6 (2013-11-25)

- new function addBracket() for annotating profile sketches with
  depth-brackets; useful for plotting diagnostic features

## aqp 1.5-6 (2013-11-15)

- new function missingDataGrid() for graphically describing the presence
  of missing data in an SPC object

## aqp 1.5-2 (2013-04-09)

CRAN release: 2013-04-18

- panel.depth_function() now prints “contributing fraction” values in
  the same color as corresponding depth-function lines and shaded areas
- panel.depth_function() gains an argument ‘cf.col’ for manually
  specifying the CF color
- panel.depth_function() gains an argument ‘cf.interval’ for manually
  specifying printed CF depths
- prepanel.depth_function() now extends x-lim by 5% in either direction
  for cleaner-looking plots
- added some details to slab() documentation
- fixed minor bug in min() and max() methods for SoilProfileCollection
  objects in the presence of missing data
- min() and max() methods for SoilProfileCollection objects now have a
  second argument for checking depth based on the presence of data in
  that column

## aqp 1.5-1 (2013-03-07)

- removed excessive checking in SoilProfileCollection init code, this
  may speed things up
  - previously identified horizonation errors may no longer result in
    ERRORS; be sure to test
- test_hz_logic() now more useful:
  - always checks for NA and overlapping horizons
  - no longer called with initialization of SoilProfileCollection
    objects
  - note that default behavior has changed since version 1.5
  - moved related documentation to test_hz_logic manual page
- new mini-vignette on dealing with bad data
  (dealing-with-bad-data.html)
- better documentation for slice()
- new warnings related to missing data in the grouping variable passed
  to slab()

## aqp 1.5 (2013-02-24)

CRAN release: 2013-02-26

- profileApply() can now return arbitrary objects = new
  subsetting/transformation possibilities
  - see ?profileApply for examples
- panel.depth_function() can now display contributing fraction values
  with grouped data
  - see multi-variate example in ?slab

## aqp 1.4-7 (2013-01-24)

- HTML version of all documentation (including images) auto-generated
  via knitr and available on the r-forge website
- new function: `texture.triangle.low.rv.high()` plots texture data with
  low-high range defined by quantiles

## aqp 1.4-6 (2013-01-03)

- updated documentation and SoilProfileCollection tutorial
- plans laid for parallel processing in
  [`slab()`](https://ncss-tech.github.io/aqp/reference/slab.md) and
  [`profileApply()`](https://ncss-tech.github.io/aqp/reference/profileApply.md)
  via ‘parallel’ package
- [`plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.md)
  gets a `density` argument for shaded coloring of horizons

## aqp 1.4-5 (2012-12-29)

- [`slab()`](https://ncss-tech.github.io/aqp/reference/slab.md)
  re-written from scratch, resulting in reduced memory footprint and
  quicker running time ! older code based on slab() is likely to now
  broken- sorry, it won’t happen again
  - the new code is much slimmer and based on aggregate() rather than
    ddply
  - function arguments have changed so be sure to check the manual page
  - user-supplied functions are now much simpler to write and rely on
    vectors rather than data.frames (= faster)
  - the next major release will contain additional examples of how to
    use the new features

## aqp 1.4 (2012-12-18)

CRAN release: 2012-12-21

- new function
  [`sim()`](https://ncss-tech.github.io/aqp/reference/sim.md) for
  simulation based on a template soil profile, proper documentation
  pending…

## aqp 1.3-3 (2012-12-06)

- new function
  [`subsetProfiles()`](https://ncss-tech.github.io/aqp/reference/subsetProfiles.md)
  for simpler subsetting of `SoilProfileCollection` objects via site or
  horizon-level attributes
- [`get.ml.hz()`](https://ncss-tech.github.io/aqp/reference/get.ml.hz.md)
  now returns a ‘confidence’ for each horizon (as a percent)
- added experimental ‘filter’ argument to profile_compare()- see manual
  page for usage
- added new argument to plot.SoilProfileCollection()- alt.label: used to
  add secondary labeling via data in [@site](https://github.com/site)
- plot.SoilProfileCollection() will now do a better job of selecting the
  location for profile IDs based on label length, font size, and figure
  size

## aqp 1.3-2 (2012-11-01)

- minor tweaks to plot.SoilProfileCollection() for improved output with
  small/large size collections
- new function get.ml.hz() attempts to determine the most likely
  horizonation after slabbing
- fixed bug in profileApply() where further arguments to FUN weren’t
  passed on to FUN
- missing data report from profile_compare() now only includes horizons
  with some data (e.g. Cr and R horizons are skipped)

## aqp 1.3-1 (2012-10-17)

- speed-bump in profileApply()
  - splitProfiles() function is no longer defined/used/needed
- bug fix in SoilProfileCollection subsetting via \[\]
  - SoilProfiles with a single horizon confused subsetting in the
    presence of spatial data

## aqp 1.3 (2012-10-07)

CRAN release: 2012-10-10

- added rbind.SoilProfileCollection() for concatenating SPC objects
  - this function performs basic sanity checks, but cannot combine
    unlike objects

## aqp 1.2-10 (2012-09-05)

- fixed minor bug in prepanel.depth_function() where an error would
  occur when input data was all NA

## aqp 1.2-9 (2012-08-31)

- new ‘unique’ method for SoilProfileCollection objects, returns indices
  of unique profiles
- fixed bug in NAMESPACE that caused an error when ‘sp’ library wasn’t
  loaded
- added another sanity check to ‘site\<-’ for cases where duplicates
  occur in the source data set
- added some new documentation to package help page see ‘help(aqp)’ for
  details

## aqp 1.2-8 (2012-08-28)

- the names() method for SoilProfileCollection objects now returns a
  named list of horizon and site column names
- improved examples: see ?sp4 and ?ca630
- fixed minor bug related to subsetting a SoilProfileCollection object,
  followed by coercion to SpatialPointsDataFrame

## aqp 1.2-7 (2012-08-23)

CRAN release: 2012-08-27

- plot() method for SoilProfileCollection object no longer sets page
  margins, this will cause some figures to change
- added demo ‘slope_effect_hz_thickness’

## aqp 1.2-6 (2012-06-26)

- fixed minor bug in panel.depth_function(): grouping + paneling ignored
  full suite of colors
- fixed minor bug in NAMESPACE
- minor bug fix in unroll(), was not previously respecting the max depth
  argument
- minor speed-bump and simplification of profile_compare()
- documentation updates
- added helper message related to profile_compare() stopping when any
  profile contains insufficient data
- profile_compare() now issues a notice when *some* data are missing,
  leading to biased results
- slice() now computes the fraction of variables within a slice that are
  missing data ! bug introduced into slab() when use.wts=TRUE \[should
  have a fix soon\]

## aqp 1.1 (2012-04-18)

- merged documentation for soil.slot() and slab()
  - slab() should be used in all places where soil.slot() was used
  - soil.slot() will disappear from the package NAMESPACE eventually, so
    don’t use it directly!
- minor bug fix in panel.depth_function()
- cleanup of documentation and examples
- added horizon boundary distinctness code conversions and plotting
  functionality
  - see ?sp1 and ?random_profile for new examples

## aqp 1.0-2 (2012-03-29)

- More NAMESPACE cleaning

## aqp 1.0-1 (2012-03-28)

- Cleaned NAMESPACE and DESCRIPTION
- removed un-necessary dependencies
- join added to the plyr imports
- added scales to the Imports as well, and removed rescaler() in the
  code, repaced by scales::rescale
- hack in munsell2rgb to avoid the ‘no visible binding for global
  variable ’munsell’ at package R CMD check and make the whole thing
  more robust (using load and system.file rather than data(…)
- Dylan is now the only maintainer, as per Uwe request
- when using plyr \*\*ply function, switched from using the .(foo)
  interface to “foo” - seems more foolproof

## aqp 1.0 (2012-03-26)

CRAN release: 2012-03-27

- 1.0 release, still missing condensed vignettes- should be ready soon
- see <https://casoilresource.lawr.ucdavis.edu/drupal/taxonomy/term/56>
  for samples
- A small bug in profile_compare() was fixed, where slices were
  evaluated as ‘soil’ based on the bottom depth of the profile, and NOT
  on the presence of actual data. See ?profile_compare for details. This
  change will have a minor affect on profile comparisons in cases where
  Cr or R horizons (usually missing most characterization data) have
  been extended down to some arbitrary depth (usually 150 or 200 cm) AND
  a maximum depth of evaluation (max_d) was set beyond the actual depth
  of most profiles in the collection.

## aqp 0.99-9.8 (2012-03-02)

- profile_compare() will now use site-level attributes if input is a
  SoilProfileCollection
  - horizon / site level data currently weighted equally
  - NOTE: this feature is new, test-first!
- minor bug fixes in profile_compare() to remove spurious warnings
- better error check in slice()
- removed old code and documentation: format_slices() and plot_slices()

## aqp 0.99-9.6 (2012-02-21)

- spurious warnings from profile_compare() caused by daisy() now
  suppressed
  - warnings were generated when calling daisy() on a matrix of all NA
    which typically occurred when using too-large a lower depth for
    evaluation of D
- preliminary support for diagnostic horizons via diagnostic_hz()
- new examples
- error and warnings messages cleaned-up

## aqp 0.99-9.52 (2012-01-31)

- converting all messages passed to the user from cat() to message() and
  warning()
- profile_compare() and slab() now default to *no* progress bars, see
  ‘progress’ argument to adjust
- profileApply() now provides access to all aspects of the
  SoilProfileCollection object
  - that means that: profileApply(SPC, function(x) … ) operates on x,
    which is a soilProfileCollection containing only profile_i *note
    that this may break functionality based on aqp 0.99-9.3*

## aqp 0.99-9.4 (2012-01-09)

- `site(SCP) <- d` now tries to merge data from <SPC@site> with ‘d’ via
  left join
  - this means that all new SPC objects will have a single column of
    [@site](https://github.com/site) data, containing profile IDs
- plot-SoilProfileCollection now tries to guess the best orientation of
  IDs
  - override with id.style=‘top’ or id.style=‘side’
- slice-SoilProfileCollection now accepts ‘.’ to define all columns
  should be returned at requested slices
  - slice(SPC, 1:50 ~ . ) \# this means all vars. ID, top, bottom are
    automatically removed

## aqp 0.99-9.1 (2011-12-27)

CRAN release: 2012-01-03

- pedonPC, NASIS, and SDA functions moved *out* of aqp, and *into* new
  package: soilDB
  - removed associated, suggested packages from aqp
  - soilDB will be on CRAN shortly
- new argument to plot(SoilProfileCollection, …, divide.hz=TRUE\|FALSE)
  that can optionally suppress plotting of dividing lines between
  horizons (suggested by Ludwig Hilger)
- new function profileApply() for applying functions by profile

## aqp 0.99-9 (2011-12-22)

CRAN release: 2011-12-27

- almost ready for AQP 1.0, vignettes are the last missing piece :)
- slice(SPC, …) is now 10-100x faster, scales linearly
- slice(SPC, …) can simultaneously slice categorical and continuous
  variables
- converted ID column in sample data to character class
- fixed a bug in slice() where NA would be returned when IDs were
  factors
- added test to depths()\<- such that factor IDs are converted into
  character IDs and a warning is issued
- added join conditions for most functions using plyr::join(), resulting
  in less chatter on the console

## aqp 0.99-8.58 (2011-12-21)

- WARNING: soil.slot.multiple() renamed to slab()
- fixed minor bug in slice(), when numerical IDs are used: ddply() and
  cast() implicitly re-order data…
- added `strict` argument to many functions, to gracefully account for
  bad horizon data
  - enforce quality control with strict=TRUE
- munsell2rgb() is now 100x faster thanks to plyr::join()
  - note that factors cannot be used in the conversion, see:
    <https://github.com/hadley/plyr/issues/43>
    - there is a check and conversion within the function that should
      prevent segfaults
- documentation updates, demo(aqp) updates, more examples
- bug fix in slice(), now works with numeric OR categorical vars, but
  NOT both…
- matrix-style subsetting functional:
  - s\[i, j\] —\> i is the profile index, and j is the horizon/slice
    index
  - s\[i, \] returns a SoilProfileCollection
  - s\[, j\] returns a SpatialPointsDataFrame when a single slice is
    used
- spatial_subset() can be used to extract members of a
  SoilProfileCollection with a geometry (uses rgeos)
- smarter \$\<- methods so that site/horizon data slots are
  auto-selected

## aqp 0.99-8.50 (2011-11-29)

- added “site(SoilProfileCollection) \<-” method for data.frame
- started VERY basic AQP Introduction vignette… still experimental
- adding coercion methods for common objects and sp-class objects
- matrix-style subsetting almost works:
  - s\[i, j\] —\> i is the profile index, and j is the horizon/slice
    index
- added a ‘slice’ method for SoilProfileCollection objects
  - returns selected variables along depth slice(s) (i.e. no
    aggregation)
- added NAMESPACE file for R \>= 2.14 compatibility
- stabilized S4 class, working on S4-izing all related functions
- preliminary documentation on the new S4 classes/methods
- logistic power peak (LPP) can now be used to generate synthetic depth
  functions
- added contributing fraction annotation in panel.depth_function()

## aqp 0.99-8.4 (2011-10-04)

- minor bug fixes and enhancements in PedonPC function
- S4 interface to soil.slot.multiple()

## aqp 0.99-8.2 (2011-09-21)

- added S4 class/methods for `SoilProfileCollection`
  - this supersedes the (now removed) S3 `SoilProfileList` classes
  - basic accessors/setters are in place, subject to change
- profile_plot() now uses the `SoilProfileCollection` class
  - *initSoilProfileList() is no longer supported; see depths() for
    similar functionality*
  - *expect some tumultuous times ahead in the API… should be ironed out
    by 1.0 release*

## aqp 0.99-8 (2011-09-14)

CRAN release: 2011-09-16

- soil.slot() will now accept boundaries defining a ‘slab’ over which
  aggregates are computed
- soil.slot.multiple() now cleanly wraps soil.slot(), accepting all
  arguments
  - these two changes make it possible to ask: “what is the wt. mean
    value of some property within this slab, and among these groups?”
  - soil.slot.multiple() now uses a formula interface: NOTE that this
    will break existing scripts (sorry)

## aqp 0.99-7 (2011-09-01)

- new functions for getting data out of PedonPC (MS Access) databases
  \[windows only for now\]

  - get_site_data_from_pedon_db() : site and pedon aggregate data
  - get_hz_data_from_pedon_db() : horizon level data
  - get_colors_from_pedon_db() : formats and mixes multiple colors /
    horizon

- implemented in mix_and_clean_colors()

- test_hz_logic() : basic function for testing horizon logic, returns
  TRUE/FALSE by ID

- parallel operations now NON-functional, while we wait for plyr to
  support doSMP…

- new ID plotting style for profile_plot() : handy when plotting large
  collections and/or long IDs

## aqp 0.99-4 (2011-08-15)

- code and documentation clean-up
- Soil Sata Access (SDA) query functions have been added
  - `mapunit_geom_by_ll_bbox()` : get map unit geometry by bounding box
  - `MUKEYS_by_ll_bbox()` : get map unit keys by bounding box
  - [`SDA_query()`](http://ncss-tech.github.io/soilDB/reference/SDA_query.md)
    : retrieve soil tabular data via query written in SQL
- additional customization added to `plotSPC`
- two new sample data sets + examples

## aqp 0.99-1 (2011-01-26)

CRAN release: 2011-02-28

- soil.slot() and profile_compare() now have support for parallel
  computation thanks to bug-fixes in plyr 1.4
  - plyr \>= 1.4, foreach, and doMC packages are required
  - specific examples are not yet documented, but should be soon
  - this feature is still experimental! testing is advised
- `profile_compare()` now calculates slice-wise dissimilarity matrices
  in 1/3 the time (thanks llply!)

## aqp 0.98-4 (2010-12-15)

- fixed minor bug in soil.slot() when computing probabilities from
  profiles that had missing horizons and that had only a single class
  within the variable to be aggregated

## aqp 0.98-1 (2010-11-23)

- added basic demo: demo(aqp)
- soil.slot() now computes aggregate probabilities over user-defined
  segments
- re-write of weighted profile aggregation functions
  - aqp package now requires Hmisc package
  - using Hmisc::wtd.{mean,var,quantile} to compute values
- better adjustment of weights when computing weighted SD
- fixes long-standing bugs with wt. mean/SD when NA present in x_i and
  not in wt_i
- weighted quantiles now computed
  - addition of new (experimental) S4 classes and methods
  - these are now in the aqp_S4 branch
- added n.depth.ticks option to profile_plot()
- profile_compare() algorithm stabilized, new default settings
- removed code in profile_compare() that is now obsolete
  - note that this will cause changes to numerical classification of
    soil profiles

## aqp 0.97-1 (2010-10-06)

- verified that weighted standard deviations are correct when seg_size
  \> 1
- removed notices about possible problems with sd calculations

## aqp 0.97 (2010-09-22)

CRAN release: 2010-09-24

- soil.slot() streamlined and functionality restored to pre-0.95
  condition

## aqp 0.96-1 (2010-09-21)

- fixed weighted mean / SD calculation when using 1 unit segments in
  soil.slot()
  - wt. mean / SD still disabled for user-defined segment sizes

## aqp 0.96 (2010-09-20)

- temporarily disabled parallel computation, will be re-added in next
  release
- bug fixes in panel.depth_function where ‘groups’ was not defined
- bug fixes and major re-factoring of soil.slot() when called with
  user-defined segment size, or segmenting vector:
  - SD values are probably too low due to an inflated ‘n’ in the
    calculation
  - calculation of weighted mean and sd is currently disabled

## aqp 0.95 (2010-09-15)

- added VERY experimental support for parallel processing based on the
  latest versions of plyr, doMC, and foreach packages
- updated vignette with technical details on aggregation and
  dissimilarity computation
- new options to profile_plot()

## aqp 0.94 (2010-08-11)

CRAN release: 2010-08-14

- fixed bug in soil.slot() when aggregating a categorical variable, with
  a user-supplied segmenting vector
- soil.slot() now requires that categorical variables be encoded as
  factors

## aqp 0.93 (2010-08-07)

- bug fixes, new documentation + examples
- AQP now requires R \>= 2.9.0

## aqp 0.92 (2010-08-03)

- including a new column in the results from soil.slot(), denoting
  number of profiles used in slice-wise aggregation
- added note to soil.slot() manual page highlighting possible problems
  with SD calculation

## aqp 0.90 (2010-07-13)

CRAN release: 2010-07-24

- better error checking on profile aggregation and classification
  functions
- most functions now require that horizon depths are integers

## aqp 0.89 (2010-07-10)

- added plot_distance_graph() function for visualizing between-profile
  dissimilarity
- updated documentation: extended manual is now accessible as a vignette
- major improvements in profile_compare() when add_soil_flag=TRUE and
  replace_na=TRUE
  - appears to create much more realistic groupings when there are both
    shallow and deep soils in the collection
  - new functionality requires further testing
- plotting under dendrograms generated by ape::plot.phylo() may need
  some manual adjustments

## aqp 0.88 (2010-07-06)

CRAN release: 2010-07-08

- new version of plyr (1.0) should speed up most functions in aqp
  package
- added support for user-defined aggregate functions in soil.slot and
  soil.slot.multiple
- planning addition of PCA by depth slice
- planning addition of equal-area spline fitting
