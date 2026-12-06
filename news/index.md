# Changelog

## sigfig 0.1.0

- Initial CRAN release.
  [`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md)
  creates numbers with known precision, and arithmetic uses the coarsest
  known precision of its inputs while keeping the full value.
- The precision is stored with run length encoding using ALTREP, so
  repeated precision uses little memory.
