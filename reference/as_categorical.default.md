# Coerce to Categorical

"Coerces" to categorical. This is the default method. It returns its
argument unchanged. It protects against errors for things that really
can't be meaningfully coerced to categorical (e.g. things without
unit-like guides).

## Usage

``` r
# Default S3 method
as_categorical(x, ...)
```

## Arguments

- x:

  object

- ...:

  ignored

## Value

same class as x

## See also

Other as_categorical:
[`as_categorical()`](https://bergsmat.github.io/yamlet/reference/as_categorical.md),
[`as_categorical.decorated()`](https://bergsmat.github.io/yamlet/reference/as_categorical.decorated.md),
[`as_categorical.dvec()`](https://bergsmat.github.io/yamlet/reference/as_categorical.dvec.md)
