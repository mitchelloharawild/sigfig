# Changelog

## sigfig 0.1.0

- Initial CRAN release.
  [`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md)
  creates numbers with known precision, given as significant figures
  (`sf`) or decimal places (`dp`). Arithmetic uses the coarsest known
  decimal places of its inputs while keeping the full value.
- [`get_dp()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md),
  [`get_sf()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md),
  [`set_dp()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md),
  [`set_sf()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md)
  and
  [`dp_runs()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md)
  give and replace the precision, and
  [`as.double()`](https://rdrr.io/r/base/double.html) gives the full
  values.
- `sigfig` vectors are ordinary double vectors with the decimal places
  in a `"dp"` attribute, so they are numeric, and saved vectors can be
  read without the package.
- The decimal places are stored with run length encoding using ALTREP,
  so repeated precision uses little memory.
