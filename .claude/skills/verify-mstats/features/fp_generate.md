# Fractional-polynomial terms

Generate specified power terms for use in a regression formula.

## How to get to it (user POV)

- `fp_generate(data, x, powers = c(...))` creates power, log, and repeated-power
  terms; `scale`, `center`, `zero`, and `catzero` control the transformation.
- The returned data retain the original columns and record transformation
  metadata as attributes.
- This is term generation only; automatic model search and selection remain
  separate work.

## Driving it with verify.R

The journey checks terms against direct power and logarithm calculations.
