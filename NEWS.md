# sigfig 0.1.0

* Initial CRAN release. `sigfig()` creates numbers with known precision, given as significant figures (`sf`) or decimal places (`dp`). Full values are kept in calculations, and rounded only for display and comparison.
* Arithmetic follows the conventional rules for significant figures (see `?"sigfig-arithmetic"`). Addition and subtraction keep the fewest decimal places, and multiplication and division the fewest significant figures. Plain numbers are exact, so scale the precision without limiting it: `sigfig(0.01, dp = 2) * 100` is `1`. A value displayed as zero has an absolute uncertainty, which multiplication scales.
* Logarithms have as many decimal places as their argument has significant figures, and `exp()` as many significant figures as its argument has decimal places. Powers, `sqrt()` and other functions keep their argument's significant figures. `sum()`, `mean()` and other summaries keep the fewest decimal places, and `prod()` the fewest significant figures.
* `get_dp()`, `get_sf()`, `set_dp()`, `set_sf()` and `dp_runs()` give and replace the precision, and `as.double()` gives the full values. `get_sf()` of zero is `dp + 1`, as `sigfig(0, sf)` has `sf - 1` decimal places.
* `sigfig` vectors are ordinary double vectors with the decimal places in a `"dp"` attribute, so they are numeric, and saved vectors can be read without the package.
* The decimal places are stored with run length encoding using ALTREP, so repeated precision uses little memory.
