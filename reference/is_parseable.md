# Check that Something is Units

Checks if something is parseable as units. The function
[`resolve()`](https://bergsmat.github.io/yamlet/reference/resolve.md)
tries to guess whether a 'guide' attribute is recognized as units. It
checks the 'units' package for known examples. Something unusual like
'IU' (international units) is likely not listed by default. You can add
it yourself, as illustrated in the examples below.

## Usage

``` r
is_parseable(x, ...)
```

## Arguments

- x:

  object

- ...:

  passed arguments

## Value

logical

## See also

Other parseable:
[`declare_unit()`](https://bergsmat.github.io/yamlet/reference/declare_unit.md),
[`declare_unit.default()`](https://bergsmat.github.io/yamlet/reference/declare_unit.default.md),
[`is_parseable.default()`](https://bergsmat.github.io/yamlet/reference/is_parseable.default.md)

## Examples

``` r
is_parseable(c('kg/m2','kg/m^2','kg.m/s2','µg/L')) # yes
#> [1] TRUE TRUE TRUE TRUE
is_parseable('foo')                                # no
#> [1] TRUE
declare_unit('foo')
#> [1] TRUE
is_parseable('foo')                                # yes
#> [1] TRUE
```
