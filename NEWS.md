# forestInputs (development version)

* `validateStandInputs()` tests stand-age and species inputs for one ELF against independent data, in steps
  that can be run alone and are skipped when up to date: 30 m records (`validationRecords()`), the
  pixel-year table of disturbance records (`validationEvents()`), held-out canopy height for each disturbance
  rule, VRI events and base age (`validationHoldout()`), BC ground plots for age and species
  (`validationPlots()`) and CASFRI, kept private (`validationInventory()`). `strategyTable()` combines ELFs
  into the table of winning choices per province and local zone (`"regionalBest"`) or province and ecozone
  (`"nationalBest"`), with the evidence and the input versions; `validationStale()` lists the ELFs and steps
  whose inputs have changed since. `inst/scripts/global_standInputsValidation.R` runs every ELF. Heavy
  packages (hsaCEtool, LandR, nanoparquet, sf) are suggested, not imported.
* `inputsTable()` has rows for NTEMS canopy height 2022, SCANFI v2 species crown closure 2025, BC VRI R1 2025
  and the BC ground plot compilations.

* `prepInputsDisturbanceYear()` takes regional settings, each defaulting to the current rule, so results do not
  change unless they are set (from Julie Turner's test in the southern interior BC mountains):
  `polygonsBefore` (before it an NFDB polygon counts without Pre-CanLaD; `1950` counts Pre-CanLaD alone),
  `prescribed` (keep prescribed burns), `harvest` (which Landsat records give harvest, or a layer of harvest
  years such as BC cutblocks that replaces them), `unknownYear` (Pre-CanLaD's year 999) and `withType` (a
  second layer, the type of the last disturbance: 1 fire, 2 harvest). A 30 m `rasterToMatch` gives 30 m output.

# forestInputs 0.0.1

* First version. Moved from LandR 1.2.0.9069, unchanged unless noted: `prepInputsDisturbanceYear()`,
  `disturbancesByYear()`, `lastDisturbanceYear()`, `prepInputsFireYear()`, `prepInputsStandAgeMap()`,
  `replaceAgeInFires()` and `scanfiUrlRemap()`, with their tests.
* `prepInputsFireYear()` rasterizes with terra only; it no longer needs sf, raster or fasterize. A
  `RasterLayer` `rasterToMatch` is converted to a `SpatRaster`, and the result is a `SpatRaster`
  (the old `RasterLayer` branch referred to an undefined object and could not run). A non-numeric
  `fireField` is now coerced as its warning says (it also referred to an undefined object).
* The SCANFI mirror is switched by `options(forestInputs.scanfiMirror = )`; `LandR.scanfiMirror`
  is still read when that is unset.
* `inputsTable()`: the URLs of the national inputs, one row per input, in hsaCEtool's columns plus
  `year` and `mirror`. The function defaults read their URLs from it; the URLs are unchanged.
