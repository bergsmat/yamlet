# Check Something is Parseable as Units

Checks if something is parseable as units. Tests against the udunits
library in units. See
[`as_units`](https://r-quantities.github.io/units/reference/units.html).
See also
[`declare_unit`](https://bergsmat.github.io/yamlet/reference/declare_unit.md)
for finer control.

## Usage

``` r
# Default S3 method
is_parseable(x, ...)
```

## Arguments

- x:

  character

- ...:

  passed arguments

## Value

logical

## See also

Other parseable:
[`declare_unit()`](https://bergsmat.github.io/yamlet/reference/declare_unit.md),
[`declare_unit.default()`](https://bergsmat.github.io/yamlet/reference/declare_unit.default.md),
[`is_parseable()`](https://bergsmat.github.io/yamlet/reference/is_parseable.md)

## Examples

``` r
is_parseable(c('kg/m2','kg/m^2','kg.m/s2','µg/L'))
#> [1] TRUE TRUE TRUE TRUE
is_parseable('foo')
#> [1] TRUE
declare_unit('foo')
#> [1] TRUE
is_parseable('foo')
#> [1] TRUE
```
