# Undo Effects of Resolve

Un-resolves explicit versions of 'guide' to implicit usage. Generic,
with methods
[`desolve.decorated`](https://bergsmat.github.io/yamlet/reference/desolve.decorated.md),
[`desolve.classified`](https://bergsmat.github.io/yamlet/reference/desolve.classified.md),
and
[`desolve.dvec`](https://bergsmat.github.io/yamlet/reference/desolve.dvec.md).
This is the reverse of
[`resolve`](https://bergsmat.github.io/yamlet/reference/resolve.md).

## Usage

``` r
desolve(x, ...)
```

## Arguments

- x:

  object

- ...:

  passed arguments

## Value

see methods

## See also

Other desolve:
[`desolve.classified()`](https://bergsmat.github.io/yamlet/reference/desolve.classified.md),
[`desolve.data.frame()`](https://bergsmat.github.io/yamlet/reference/desolve.data.frame.md),
[`desolve.decorated()`](https://bergsmat.github.io/yamlet/reference/desolve.decorated.md),
[`desolve.default()`](https://bergsmat.github.io/yamlet/reference/desolve.default.md),
[`desolve.dvec()`](https://bergsmat.github.io/yamlet/reference/desolve.dvec.md)

## Examples

``` r

library(tibble)
library(magrittr)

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

# We display x.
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

# We display the resolved form, then switch back.
x %<>% resolve
x
#> # A tibble: 8 × 9
#>   SUBJID STUDY  AGE    SEX     WT     TIME   EVID        AMT    DV    
#>   <dvec> <dvec> <dvec> <clfac> <dvec> <dvec> <clfac>     <dvec> <dvec>
#> 1 101-01 101    45     Female  70     0      Dose        20     NA    
#> 2 101-01 101    45     Female  70     1      Observation NA      1    
#> 3 101-02 101    50     Male    75     0      Dose        20     NA    
#> 4 101-02 101    50     Male    75     2      Observation NA     10    
#> 5 201-01 201    55     Male    80     0      Dose        20     NA    
#> 6 201-01 201    55     Male    80     4      Observation NA      5    
#> 7 201-02 201    35     Female  65     0      Dose        20     NA    
#> 8 201-02 201    35     Female  65     8      Observation NA      3    

x %<>% desolve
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


```
