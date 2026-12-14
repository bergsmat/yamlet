# Coerce to Decorated by Default

Coerces to class 'decorated' by decorating (by default) with an empty
list.

## Usage

``` r
# Default S3 method
as_decorated(x, meta = "-", ...)
```

## Arguments

- x:

  object

- meta:

  see
  [`decorate.list`](https://bergsmat.github.io/yamlet/reference/decorate.list.md)

- ...:

  passed arguments

## Value

decorated

## See also

Other decorate:
[`as_decorated()`](https://bergsmat.github.io/yamlet/reference/as_decorated.md),
[`decorate()`](https://bergsmat.github.io/yamlet/reference/decorate.md),
[`decorate.character()`](https://bergsmat.github.io/yamlet/reference/decorate.character.md),
[`decorate.data.frame()`](https://bergsmat.github.io/yamlet/reference/decorate.data.frame.md),
[`decorate.list()`](https://bergsmat.github.io/yamlet/reference/decorate.list.md),
[`decorations()`](https://bergsmat.github.io/yamlet/reference/decorations.md),
[`decorations.data.frame()`](https://bergsmat.github.io/yamlet/reference/decorations.data.frame.md),
[`undecorate()`](https://bergsmat.github.io/yamlet/reference/undecorate.md),
[`undecorate.default()`](https://bergsmat.github.io/yamlet/reference/undecorate.default.md)

## Examples

``` r
class(Puromycin)
#> [1] "data.frame"
class(as_decorated(Puromycin))
#> [1] "decorated"  "data.frame"
```
