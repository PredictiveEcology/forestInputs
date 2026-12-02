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
