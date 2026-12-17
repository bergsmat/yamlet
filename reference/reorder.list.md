# Reorder a List

Reorders a list. Creates temporary default names where missing by means
of [`deparse1`](https://rdrr.io/r/base/deparse.html). Use dplyr-style
selection rules to reorder the list by name. It is an error if the
effective names are not unique.

## Usage

``` r
# S3 method for class 'list'
reorder(x, ...)
```

## Arguments

- x:

  list

- ...:

  unnamed arguments whose values are the actual or implied element names

## Value

list (named if x was named)

## Examples

``` r
library(magrittr)
x <- list(a = 1, b = 2, 3, NULL)
x %>% reorder(`NULL`, b, a, `3`)
#> [[1]]
#> NULL
#> 
#> $b
#> [1] 2
#> 
#> $a
#> [1] 1
#> 
#> [[4]]
#> [1] 3
#> 
x %>% reorder(`3`, everything())
#> [[1]]
#> [1] 3
#> 
#> $a
#> [1] 1
#> 
#> $b
#> [1] 2
#> 
#> [[4]]
#> NULL
#> 

```
