# Enscript Data Frame

Enscripts data.frame. Coerces first using as_decorated().

## Usage

``` r
# S3 method for class 'data.frame'
enscript(x, ...)
```

## Arguments

- x:

  data.frame

- ...:

  ignored

## Value

decorated

## See also

Other enscript:
[`enscript()`](https://bergsmat.github.io/yamlet/reference/enscript.md),
[`enscript.decorated()`](https://bergsmat.github.io/yamlet/reference/enscript.decorated.md),
[`enscript.default()`](https://bergsmat.github.io/yamlet/reference/enscript.default.md)

## Examples

``` r
head(enscript(Theoph))
#>   Subject   Wt Dose Time  conc
#> 1       1 79.6 4.02 0.00  0.74
#> 2       1 79.6 4.02 0.25  2.84
#> 3       1 79.6 4.02 0.57  6.57
#> 4       1 79.6 4.02 1.12 10.50
#> 5       1 79.6 4.02 2.02  9.66
#> 6       1 79.6 4.02 3.82  8.58
```
