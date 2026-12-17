# Drop Unused Guide Elements

Drops unused guide elements. Generic, with methods
[`drop_unused.dvec`](https://bergsmat.github.io/yamlet/reference/drop_unused.dvec.md)
and
[`drop_unused.classified`](https://bergsmat.github.io/yamlet/reference/drop_unused.classified.md).

## Usage

``` r
drop_unused(x, ...)
```

## Arguments

- x:

  object

- ...:

  passed arguments

## See also

Other drop_unused:
[`drop_unused.classified()`](https://bergsmat.github.io/yamlet/reference/drop_unused.classified.md),
[`drop_unused.decorated()`](https://bergsmat.github.io/yamlet/reference/drop_unused.decorated.md),
[`drop_unused.default()`](https://bergsmat.github.io/yamlet/reference/drop_unused.default.md),
[`drop_unused.dvec()`](https://bergsmat.github.io/yamlet/reference/drop_unused.dvec.md)

## Examples

``` r
library(tibble)
library(magrittr)
library(dplyr)
library(wrangle)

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
STUDYC: Study Identifier
AGE:    [ Age, year ]
SEX:    [ Sex, [ Male: 1, Female: 0 ]]
WT:     [ Baseline Body Weight, kg ]
TIME:   [ Time Since First Dose, h ]
EVID:   [ Event Type, [ Observation: 0, Dose: 1, Other: 2 ]]
AMT:    [ Dose Amount, mg ]
DV:     [ Drug Concentration, ng/mL ]

')

x%$% EVID %>% attr('guide')
#> $Observation
#> [1] 0
#> 
#> $Dose
#> [1] 1
#> 
#> $Other
#> [1] 2
#> 

x%$% EVID %>% drop_unused %>% attr('guide')
#> $Observation
#> [1] 0
#> 
#> $Dose
#> [1] 1
#> 

x %>% drop_unused %>% decorations(EVID)
#> - EVID
#>  - label: Event Type
#>  - guide
#>   - Observation: 0
#>   - Dose: 1

x %>% resolve %>% drop_unused %>% decorations(EVID)
#> - EVID
#>  - label: Event Type
#>  - codelist
#>   - 0: Observation
#>   - 1: Dose
```
