# PEcAnRTM 1.9.1.9000

## Fixed

* `summary_simple()` and `summary_mvnorm()` now check `!is.null(colnames(samples))` instead of `colnames(samples) != NULL` so unnamed sample matrices are rejected immediately (#4303).

# PEcAnRTM 1.9.1

* Added keywords and bug reporting URL to DESCRIPTION. No code changes in this version.



# PEcAnRTM 1.7.4

## License change
* PEcAnRTM is now distributed under the BSD three-clause license instead of the NCSA Open Source license.

## Fixed
* Roxygen fixes
* Fixed vignette compilation

## Added
* Added a `NEWS.md` file to track changes to the package. Prior to this point changes are tracked in the main CHANGELOG for the PEcAn repository.
