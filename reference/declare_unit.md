# Declare a Valid Unit

Declares a valid unit, overwriting by default. Generic, with method
[`declare_unit.default`](https://bergsmat.github.io/yamlet/reference/declare_unit.default.md).
if resolve() does not recognize a guide as 'units', you may want to
declare it.

## Usage

``` r
declare_unit(x, ...)
```

## Arguments

- x:

  object

- ...:

  passed arguments

## Details

Unlike the underlying function
[`install_unit`](https://r-quantities.github.io/units/reference/install_unit.html),
this function silently overwrites an existing installed unit instead of
returning an error. You can explicitly use units interface for finer
control.

## See also

Other parseable:
[`declare_unit.default()`](https://bergsmat.github.io/yamlet/reference/declare_unit.default.md),
[`is_parseable()`](https://bergsmat.github.io/yamlet/reference/is_parseable.md),
[`is_parseable.default()`](https://bergsmat.github.io/yamlet/reference/is_parseable.default.md)

## Examples

``` r
is_parseable(c(
  'kg/m2','kg/m^2',  # yes
  'kg.m/s2','µg/L'   # yes
))                   # yes
#> [1] TRUE TRUE TRUE TRUE
is_parseable('foo')  # no
#> [1] FALSE
declare_unit('foo')
#> [1] TRUE
is_parseable('foo')  # yes
#> [1] TRUE
declare_unit('foo')  # repeatable
#> [1] TRUE
```
