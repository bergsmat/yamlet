# Drop Unused Guide Elements for Decorated Vectors

Drops unused guide elements for class 'dvec'. Variables that resolve to
'classified' are passed to
[`drop_unused.classified`](https://bergsmat.github.io/yamlet/reference/drop_unused.classified.md)
and then to
[`desolve`](https://bergsmat.github.io/yamlet/reference/desolve.md).

## Usage

``` r
# S3 method for class 'dvec'
drop_unused(x, ...)
```

## Arguments

- x:

  dvec

- ...:

  passed to
  [`resolve`](https://bergsmat.github.io/yamlet/reference/resolve.md),
  [`desolve`](https://bergsmat.github.io/yamlet/reference/desolve.md),
  and
  [`classified`](https://bergsmat.github.io/yamlet/reference/classified.md)

## Value

dvec

## See also

Other drop_unused:
[`drop_unused()`](https://bergsmat.github.io/yamlet/reference/drop_unused.md),
[`drop_unused.classified()`](https://bergsmat.github.io/yamlet/reference/drop_unused.classified.md),
[`drop_unused.decorated()`](https://bergsmat.github.io/yamlet/reference/drop_unused.decorated.md),
[`drop_unused.default()`](https://bergsmat.github.io/yamlet/reference/drop_unused.default.md)
