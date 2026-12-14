# Enforce Canonical Attribute Order

Enforce canonical attribute order. Generic, with method:
[`canonical.decorated`](https://bergsmat.github.io/yamlet/reference/canonical.decorated.md).
Yamlet decorations are implemented as column attributes, which have no
order per se. For storage purposes, it makes sense to sort them in
canonical order. See examples.

## Usage

``` r
canonical(x, ...)
```

## Arguments

- x:

  object

- ...:

  passed arguments

## Value

list

## See also

Other canonical:
[`canonical.decorated()`](https://bergsmat.github.io/yamlet/reference/canonical.decorated.md),
[`canonical.yamlet()`](https://bergsmat.github.io/yamlet/reference/canonical.yamlet.md)

## Examples

``` r
library(tibble)
library(magrittr)

# We make some sample data.

x <- tribble(
~SUBJID,  ~AGE, ~WT,
'101-01', 45,   70,
'101-02', 50,   75,
'201-01', 55,   80,
'201-02', 35,   65
)

# Nothing stops us from supplying labels in units in unconventional order.

x %<>% decorate('

SUBJID: Subject Identifier
AGE:    [ label: Age,  guide: year ]
WT:     [ guide: kg,   label: Baseline Body Weight]
')

# Checking decorations shows what we wrote.

decorations(x)
#> - SUBJID
#>  - label: Subject Identifier
#> - AGE
#>  - label: Age
#>  - guide: year
#> - WT
#>  - guide: kg
#>  - label: Baseline Body Weight

# canonical() forces attribute order to match.

canonical(decorations(x))
#> - SUBJID
#>  - label: Subject Identifier
#> - AGE
#>  - label: Age
#>  - guide: year
#> - WT
#>  - label: Baseline Body Weight
#>  - guide: kg
decorations(canonical(x)) # same result
#> - SUBJID
#>  - label: Subject Identifier
#> - AGE
#>  - label: Age
#>  - guide: year
#> - WT
#>  - label: Baseline Body Weight
#>  - guide: kg
```
