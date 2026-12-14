# Create Classified Objects

Creates a "classified" object. Generic, with method
[`classified.default`](https://bergsmat.github.io/yamlet/reference/classified.default.md).
The default method creates a factor with a "codelist" attribute that
supports reversion to original values.

## Usage

``` r
classified(x, ...)
```

## Arguments

- x:

  object of dispatch

- ...:

  passed arguments

## Value

typically "classified factor"

## See also

Other classified:
[`[.classified()`](https://bergsmat.github.io/yamlet/reference/sub-.classified.md),
`[<-.classified()`,
[`[[.classified()`](https://bergsmat.github.io/yamlet/reference/sub-sub-.classified.md),
`[[<-.classified()`,
[`as.integer.classified()`](https://bergsmat.github.io/yamlet/reference/as.integer.classified.md),
[`c.classified()`](https://bergsmat.github.io/yamlet/reference/c.classified.md),
[`classified.classified()`](https://bergsmat.github.io/yamlet/reference/classified.classified.md),
[`classified.data.frame()`](https://bergsmat.github.io/yamlet/reference/classified.data.frame.md),
[`classified.default()`](https://bergsmat.github.io/yamlet/reference/classified.default.md),
[`classified.dvec()`](https://bergsmat.github.io/yamlet/reference/classified.dvec.md),
[`classified.factor()`](https://bergsmat.github.io/yamlet/reference/classified.factor.md),
[`desolve.classified()`](https://bergsmat.github.io/yamlet/reference/desolve.classified.md),
[`unclassified()`](https://bergsmat.github.io/yamlet/reference/unclassified.md),
[`unclassified.classified()`](https://bergsmat.github.io/yamlet/reference/unclassified.classified.md),
[`unclassified.data.frame()`](https://bergsmat.github.io/yamlet/reference/unclassified.data.frame.md)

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

# The decorations indicate that SEX is factor-like.
# At the moment, it is numeric (effectively integer).
# On resolve(), it becomes classified.

x %$% SEX %>% str
#>  'dvec' num [1:8] 0 0 1 1 1 1 0 0
#>  - attr(*, "label")= chr "Sex"
#>  - attr(*, "guide")=List of 2
#>   ..$ Male  : int 1
#>   ..$ Female: int 0
x %>% resolve %$% SEX %>% str
#>  Factor w/ 2 levels "Male","Female": 2 2 1 1 1 1 2 2
#>  - attr(*, "label")= chr "Sex"
#>  - attr(*, "codelist")=List of 2
#>   ..$ 1: chr "Male"
#>   ..$ 0: chr "Female"
x %>% resolve %$% SEX %>% class
#> [1] "classified" "factor"    

# Assuming one-to-one levels and labels, a classified factor
# can be reverted to original form.

x %>% resolve(SEX)
#> # A tibble: 8 × 9
#>   SUBJID STUDY  AGE    SEX     WT     TIME   EVID   AMT    DV    
#>   <dvec> <dvec> <dvec> <clfac> <dvec> <dvec> <dvec> <dvec> <dvec>
#> 1 101-01 101    45     Female  70     0      1      20     NA    
#> 2 101-01 101    45     Female  70     1      0      NA      1    
#> 3 101-02 101    50     Male    75     0      1      20     NA    
#> 4 101-02 101    50     Male    75     2      0      NA     10    
#> 5 201-01 201    55     Male    80     0      1      20     NA    
#> 6 201-01 201    55     Male    80     4      0      NA      5    
#> 7 201-02 201    35     Female  65     0      1      20     NA    
#> 8 201-02 201    35     Female  65     8      0      NA      3    
x %>% resolve(SEX) %>% desolve(SEX)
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
