# PEcAn.dvmdostem 1.7.5.9000

* `enforce.runmask.cmt.vegmap.harmony()` checks `length(enabled_px) != 2` properly so single-pixel run masks are accepted (#4294).
* Removed `tests/Rcheck_reference.log`, which was used to ignore historic check messages that have now been fixed.



# PEcAn.dvmdostem 1.7.5

* model2netcdf.dvmdostem no longer writes separate `<year>.nc.var` files for every year of output. Use `PEcAn.utils::nc_write_varfiles()` to create these as needed.


# PEcAn.dvmdostem 1.7.4

## License change
* PEcAn.dvmdostem is now distributed under the BSD three-clause license instead of the NCSA Open Source license.

## Added
* Added a `NEWS.md` file to track changes to the package. Prior to this point changes are tracked in the main CHANGELOG for the PEcAn repository.
