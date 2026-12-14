# Coerce to Decorated

Coerces to class 'decorated'. Generic, with method
[`as_decorated.default`](https://bergsmat.github.io/yamlet/reference/as_decorated.default.md).

## Usage

``` r
as_decorated(x, ...)
```

## Arguments

- x:

  object

- ...:

  passed arguments

## Value

decorated

## See also

Other decorate:
[`as_decorated.default()`](https://bergsmat.github.io/yamlet/reference/as_decorated.default.md),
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
