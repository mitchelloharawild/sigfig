# sigfig: Numeric Vectors with Known Precision

A semantic data type for numbers with known precision, given as
significant figures or decimal places. Each element pairs a double
precision value with the number of decimal places (or with negative
decimal places, the powers of ten) to which it is known. Values are
displayed exactly as described by their precision, and arithmetic
follows the conventional rules for significant figures: addition keeps
the fewest decimal places (3.2 + 4.12 is 7.3) and multiplication the
fewest significant figures (1.5 \* 0.25 is 0.38). Digits beyond the
known precision never change what a result means, while full values are
kept for continuous calculations, so rounding error does not accumulate.
Vectors are ordinary doubles with the decimal places in an attribute, so
remain usable as plain numbers. The decimal places are stored with
run-length encoding using ALTREP (Alternative Representations for R
Objects), allowing the same precision to be repeated many times
throughout a vector with minimal memory use.

## See also

Useful links:

- <https://pkg.mitchelloharawild.com/sigfig/>

- <https://github.com/mitchelloharawild/sigfig>

- Report bugs at <https://github.com/mitchelloharawild/sigfig/issues>

## Author

**Maintainer**: Mitchell O'Hara-Wild <mail@mitchelloharawild.com>
([ORCID](https://orcid.org/0000-0001-6729-7695)) \[copyright holder\]

Authors:

- Mitchell O'Hara-Wild <mail@mitchelloharawild.com>
  ([ORCID](https://orcid.org/0000-0001-6729-7695)) \[copyright holder\]
