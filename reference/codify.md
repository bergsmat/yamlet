# Convert Levels to Integer Codes

Converts levels to integer codes. Generic, with method
[`codify.default`](https://bergsmat.github.io/yamlet/reference/codify.default.md).
Character, factor, and classified variables are replaced with integers
(optionally with an offset) while documenting decodes in a codelist.
codify() supplies codes for decodes; see also
[`mimic`](https://bergsmat.github.io/yamlet/reference/mimic.md), which
supplies decodes for codes.

## Usage

``` r
codify(x, ...)
```

## Arguments

- x:

  object

- ...:

  passed arguments

## Value

typically integer

## See also

Other codify:
[`codify.default()`](https://bergsmat.github.io/yamlet/reference/codify.default.md)

## Examples

``` r

library(tibble)
library(magrittr)

# We create some sample data.

x <- tribble(
  ~SUBJID,  ~STUDY, ~AGE, ~SEX, ~WT, ~TIME, ~EVID, ~AMT, ~DV,
  '101-01', 101,    45,   0,    70,  0,     1,     20,   NA,
  '101-01', 101,    45,   0,    70,  1,     0,     NA,    1,
  '101-02', 101,    50,   1,    75,  0,     1,     20,   NA,
  '101-02', 101,    50,   1,    75,  2,     0,     NA,   10,
  '201-01', 201,    55,   1,    80,  0,     1,     20,   NA,
  '201-01', 201,    55,   1,    80,  4,     0,     NA,    5,
  '201-02', 201,    35,   0,    65,  0,     1,     20,   NA,
  '201-02', 201,    35,   0,    65,  8,     0,     NA,    3
)

# We create a simple integer representation for SUBJID, 
# offset by 1000.

x$SUBJID %<>% codify(1000)
x
#> # A tibble: 8 × 9
#>   SUBJID STUDY   AGE   SEX    WT  TIME  EVID   AMT    DV
#>   <dvec> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#> 1 1001     101    45     0    70     0     1    20    NA
#> 2 1001     101    45     0    70     1     0    NA     1
#> 3 1002     101    50     1    75     0     1    20    NA
#> 4 1002     101    50     1    75     2     0    NA    10
#> 5 1003     201    55     1    80     0     1    20    NA
#> 6 1003     201    55     1    80     4     0    NA     5
#> 7 1004     201    35     0    65     0     1    20    NA
#> 8 1004     201    35     0    65     8     0    NA     3
x %>% decorations(SUBJID)
#> - SUBJID
#>  - guide
#>   - 101-01: 1001
#>   - 101-02: 1002
#>   - 201-01: 1003
#>   - 201-02: 1004

```
