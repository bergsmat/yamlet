# Undecorate an Object

Undecorates an object. Generic, with method
[`undecorate.default`](https://bergsmat.github.io/yamlet/reference/undecorate.default.md).
When decorations "get in the way", use this to strip your object down to
bare metal.

## Usage

``` r
undecorate(x, ...)
```

## Arguments

- x:

  object

- ...:

  passed arguments

## Value

a list-like object, typically data.frame

## See also

Other decorate:
[`as_decorated()`](https://bergsmat.github.io/yamlet/reference/as_decorated.md),
[`as_decorated.default()`](https://bergsmat.github.io/yamlet/reference/as_decorated.default.md),
[`decorate()`](https://bergsmat.github.io/yamlet/reference/decorate.md),
[`decorate.character()`](https://bergsmat.github.io/yamlet/reference/decorate.character.md),
[`decorate.data.frame()`](https://bergsmat.github.io/yamlet/reference/decorate.data.frame.md),
[`decorate.list()`](https://bergsmat.github.io/yamlet/reference/decorate.list.md),
[`decorations()`](https://bergsmat.github.io/yamlet/reference/decorations.md),
[`decorations.data.frame()`](https://bergsmat.github.io/yamlet/reference/decorations.data.frame.md),
[`undecorate.default()`](https://bergsmat.github.io/yamlet/reference/undecorate.default.md)

## Examples

``` r

library(tibble)
library(magrittr)
library(yamlet)

# We create some sample data, and decorate it.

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

x %<>% decorate('

SUBJID: Subject Identifier
STUDY:  Study Identifier
AGE:    [ Age, year ]
SEX:    [ Sex, [ Male: 1, Female: 0 ]]
WT:     [ Baseline Body Weight, kg ]
TIME:   [ Time Since First Dose, h ]
EVID:   [ Event Type, [ Observation: 0, Dose: 1 ]]
AMT:    [ Dose Amount, mg ]
DV:     [ Drug Concentration, ng/mL ]

')

# Pretend this breaks something.  
# No time to fix!
# Just remove the decorations and keep programming.

x
#> # A tibble: 8 × 9
#>   SUBJID STUDY  AGE    SEX    WT     TIME   EVID   AMT    DV    
#>   <dvec> <dvec> <dvec> <dvec> <dvec> <dvec> <dvec> <dvec> <dvec>
#> 1 101-01 101    45     0      70     0      1      20     NA    
#> 2 101-01 101    45     0      70     1      0      NA      1    
#> 3 101-02 101    50     1      75     0      1      20     NA    
#> 4 101-02 101    50     1      75     2      0      NA     10    
#> 5 201-01 201    55     1      80     0      1      20     NA    
#> 6 201-01 201    55     1      80     4      0      NA      5    
#> 7 201-02 201    35     0      65     0      1      20     NA    
#> 8 201-02 201    35     0      65     8      0      NA      3    
x %<>% undecorate
x
#> # A tibble: 8 × 9
#>   SUBJID STUDY   AGE   SEX    WT  TIME  EVID   AMT    DV
#>   <chr>  <int> <int> <int> <int> <int> <int> <int> <int>
#> 1 101-01   101    45     0    70     0     1    20    NA
#> 2 101-01   101    45     0    70     1     0    NA     1
#> 3 101-02   101    50     1    75     0     1    20    NA
#> 4 101-02   101    50     1    75     2     0    NA    10
#> 5 201-01   201    55     1    80     0     1    20    NA
#> 6 201-01   201    55     1    80     4     0    NA     5
#> 7 201-02   201    35     0    65     0     1    20    NA
#> 8 201-02   201    35     0    65     8     0    NA     3


```
