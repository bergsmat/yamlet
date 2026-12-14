# Declare a Valid Unit

Declares a valid unit, overwriting by default. Generic, with method
`declare_unit.default`. if resolve() does not recognize a guide as
'units', you may want to declare it.

## Usage

``` r
# Default S3 method
declare_unit(x, ..., overwrite = TRUE)
```

## Arguments

- x:

  character

- ...:

  ignored arguments

- overwrite:

  whether to attempt removal before installing

## Value

logical

## Details

We deliberately mask the underlying function
[`install_unit`](https://r-quantities.github.io/units/reference/install_unit.html)
with a substitute that silently overwrites an existing installed unit
instead of returning an error. You can explicitly use units interface
for finer control.

## See also

Other parseable:
[`declare_unit()`](https://bergsmat.github.io/yamlet/reference/declare_unit.md),
[`is_parseable()`](https://bergsmat.github.io/yamlet/reference/is_parseable.md),
[`is_parseable.default()`](https://bergsmat.github.io/yamlet/reference/is_parseable.default.md)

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
declare_unit('foo') # repeatable
#> [1] TRUE
```
