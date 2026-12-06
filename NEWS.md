# sigfig 0.1.0

* Initial CRAN release. `sigfig()` creates numbers with known precision, given as significant figures (`sf`) or decimal places (`dp`). Arithmetic uses the coarsest known decimal places of its inputs while keeping the full value.
* `get_dp()`, `get_sf()`, `set_dp()`, `set_sf()` and `dp_runs()` give and replace the precision, and `as.double()` gives the full values.
* `sigfig` vectors are ordinary double vectors with the decimal places in a `"dp"` attribute, so they are numeric, and saved vectors can be read without the package.
* The decimal places are stored with run length encoding using ALTREP, so repeated precision uses little memory.
