# Identify Selected Names by Default

Evaluates un-named arguments in `...` using
[`select`](https://dplyr.tidyverse.org/reference/select.html) rules,
returning explicit names in x. Returns all (non-empty) names by default
(if no dots supplied).

## Usage

``` r
# Default S3 method
selected(x, ..., expand = TRUE)
```

## Arguments

- x:

  object

- ...:

  to [`select`](https://dplyr.tidyverse.org/reference/select.html)

- expand:

  if true, selecting nothing expands to selecting everything

## Value

character: names in x

## See also

Other modify:
[`modify()`](https://bergsmat.github.io/yamlet/reference/modify.md),
[`modify.default()`](https://bergsmat.github.io/yamlet/reference/modify.default.md),
[`named()`](https://bergsmat.github.io/yamlet/reference/named.md),
[`selected()`](https://bergsmat.github.io/yamlet/reference/selected.md)

## Examples

``` r
library(magrittr)
list(a = 1, b = 1:10, c = letters) %>%
selected(b:c)
#> [1] "b" "c"
#> attr(,"class")
#> [1] "selected"  "character"
```
