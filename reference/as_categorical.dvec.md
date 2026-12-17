# Coerce dvec to Categorical

Coerces 'dvec' to categorical. Briefly, a continuous variable with units
(and a small set of existing values) is converted to a factor-ready
variable. Candidates are returned unchanged unless they have a guide
attribute that is recognized as a unit.

## Usage

``` r
# S3 method for class 'dvec'
as_categorical(x, ...)
```

## Arguments

- x:

  dvec

- ...:

  ignored

## Value

dvec

## See also

Other as_categorical:
[`as_categorical()`](https://bergsmat.github.io/yamlet/reference/as_categorical.md),
[`as_categorical.decorated()`](https://bergsmat.github.io/yamlet/reference/as_categorical.decorated.md),
[`as_categorical.default()`](https://bergsmat.github.io/yamlet/reference/as_categorical.default.md)
