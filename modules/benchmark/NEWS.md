# PEcAn.benchmark 1.7.5.9000

## License change

PEcAn.benchmark is now distributed under the BSD three-clause license instead of the NCSA Open Source license.

## Added

* Added Python pipeline (`inst/ilamb/`) to convert PEcAn SDA reanalysis GeoTIFFs to ILAMB-compatible CF netCDF (cVeg, cSoil, mrsol, lai) with unit tests (#4019).

## Fixed

* `inst/ilamb/calibration/regional_diagnostics.py`: `stratified_calibration()` now applies its ten-site gate to the number of valid (non-missing) observations in a group instead of the raw site count, so a group with nine usable observations and one missing one no longer reports coverage and spread-skill computed from just the nine sites (#4372).

* `metric_PPMC()`: added `use = "pairwise.complete.obs"` to `stats::cor()` so the Pearson correlation is computed on available pairs rather than returning `NA` whenever any observation is missing. This matches the behaviour of `metric_cor()` in the same package.

* Improved clarity of code examples that are not run at check time.


# PEcAn.benchmark 1.7.5

* Added keywords and bug reporting URL to DESCRIPTION.
* No code changes in this release.


# PEcAn.benchmark 1.7.4

* Removed Browndog support
* Documentation fixes

# PEcAnA.benchmark 1.7.1

* All changes in 1.7.1 and earlier were recorded in a single file for all of the PEcAn packages; please see https://github.com/PecanProject/pecan/blob/v1.7.1/CHANGELOG.md for details.

