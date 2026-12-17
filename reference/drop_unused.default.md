# Drop Unused Guide Elements

This default method returns its argument unmodified. The goal is to
support object types for which the behavior is irrelevant or undefined.

## Usage

``` r
# Default S3 method
drop_unused(x, ...)
```

## Arguments

- x:

  object

- ...:

  ignored arguments

## Value

same class as x

## See also

Other drop_unused:
[`drop_unused()`](https://bergsmat.github.io/yamlet/reference/drop_unused.md),
[`drop_unused.classified()`](https://bergsmat.github.io/yamlet/reference/drop_unused.classified.md),
[`drop_unused.decorated()`](https://bergsmat.github.io/yamlet/reference/drop_unused.decorated.md),
[`drop_unused.dvec()`](https://bergsmat.github.io/yamlet/reference/drop_unused.dvec.md)
