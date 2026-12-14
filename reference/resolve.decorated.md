# Resolve Guide for Decorated

Resolves implicit usage of default key 'guide' to explicit usage for
decorated class. Calls
[`explicit_guide`](https://bergsmat.github.io/yamlet/reference/explicit_guide.md),
[`classified`](https://bergsmat.github.io/yamlet/reference/classified.md),
and
[`make_title`](https://bergsmat.github.io/yamlet/reference/make_title.md).

## Usage

``` r
# S3 method for class 'decorated'
resolve(x, ..., scripted = FALSE)
```

## Arguments

- x:

  decorated

- ...:

  passed to
  [`explicit_guide`](https://bergsmat.github.io/yamlet/reference/explicit_guide.md),
  [`classified`](https://bergsmat.github.io/yamlet/reference/classified.md),
  and
  [`make_title`](https://bergsmat.github.io/yamlet/reference/make_title.md)

- scripted:

  logical; invokes
  [`enscript.decorated`](https://bergsmat.github.io/yamlet/reference/enscript.decorated.md)
  if TRUE

## Value

decorated

## See also

Other resolve:
[`resolve()`](https://bergsmat.github.io/yamlet/reference/resolve.md),
[`resolve.classified()`](https://bergsmat.github.io/yamlet/reference/resolve.classified.md),
[`resolve.data.frame()`](https://bergsmat.github.io/yamlet/reference/resolve.data.frame.md),
[`resolve.default()`](https://bergsmat.github.io/yamlet/reference/resolve.default.md),
[`resolve.dvec()`](https://bergsmat.github.io/yamlet/reference/resolve.dvec.md),
[`resolve.factor()`](https://bergsmat.github.io/yamlet/reference/resolve.factor.md)

## Examples

``` r
# generate some decorated data
library(magrittr)
file <- system.file(package = 'yamlet', 'extdata','quinidine.csv')
x <- decorate(file)
x %>% decorations(Age, glyco)
#> - Age
#>  - label: baseline subject age
#>  - guide: year
#> - glyco
#>  - label: alpha-1 acid glycoprotein concentration
#>  - guide: mg/dL

# resolve everything, and show selected decorations
x %>% resolve %>% decorations(Age, glyco)
#> - Age
#>  - label: baseline subject age
#>  - units: year
#>  - title: baseline subject age (year)
#> - glyco
#>  - label: alpha-1 acid glycoprotein concentration
#>  - units: mg/dL
#>  - title: alpha-1 acid glycoprotein concentration (mg/dL)

# resolve selectively, and show selected decorations
x %>% resolve(glyco) %>% decorations(Age, glyco)
#> - Age
#>  - label: baseline subject age
#>  - guide: year
#> - glyco
#>  - label: alpha-1 acid glycoprotein concentration
#>  - units: mg/dL
#>  - title: alpha-1 acid glycoprotein concentration (mg/dL)
```
