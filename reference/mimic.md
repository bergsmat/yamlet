# Mimic Another Variable

Mimic another variable by adopting its values as labels. Generic, with
method
[`mimic.default`](https://bergsmat.github.io/yamlet/reference/mimic.default.md).
`mimic` generates "decodes", whereas
[`codify`](https://bergsmat.github.io/yamlet/reference/codify.md)
creates "codes".

## Usage

``` r
mimic(x, ...)
```

## Arguments

- x:

  object

- ...:

  passed arguments

## Value

see methods

## See also

Other mimic:
[`mimic.classified()`](https://bergsmat.github.io/yamlet/reference/mimic.classified.md),
[`mimic.default()`](https://bergsmat.github.io/yamlet/reference/mimic.default.md)

## Examples

``` r
library(tibble)
library(magrittr)
library(dplyr)
library(wrangle)

# We create some sample data, and decorate it.

x <- tribble(
  ~SUBJID,  ~STUDY, ~STUDYC,   ~AGE, ~SEX, ~WT, ~TIME, ~EVID, ~AMT, ~DV,
  '101-01', 101,    'ABC-101', 45,   0,    70,  0,     1,     20,   NA,
  '101-01', 101,    'ABC-101', 45,   0,    70,  1,     0,     NA,    1,
  '101-02', 101,    'ABC-101', 50,   1,    75,  0,     1,     20,   NA,
  '101-02', 101,    'ABC-101', 50,   1,    75,  2,     0,     NA,   10,
  '201-01', 201,    'ABC-201', 55,   1,    80,  0,     1,     20,   NA,
  '201-01', 201,    'ABC-201', 55,   1,    80,  4,     0,     NA,    5,
  '201-02', 201,    'ABC-201', 35,   0,    65,  0,     1,     20,   NA,
  '201-02', 201,    'ABC-201', 35,   0,    65,  8,     0,     NA,    3
)

x %<>% decorate('

SUBJID: Subject Identifier
STUDY:  Study Identifier
STUDYC: Study Identifier
AGE:    [ Age, year ]
SEX:    [ Sex, [ Male: 1, Female: 0 ]]
WT:     [ Baseline Body Weight, kg ]
TIME:   [ Time Since First Dose, h ]
EVID:   [ Event Type, [ Observation: 0, Dose: 1 ]]
AMT:    [ Dose Amount, mg ]
DV:     [ Drug Concentration, ng/mL ]

')

# Notice that STUDY is integer levels,
# and STUDYC is suitable as labels for those levels.
# We make STUDY mimic STUDYC.

x %<>% mutate(STUDY = STUDY %>% mimic(STUDYC))
x %>% decorations(STUDY)
#> - STUDY
#>  - label: Study Identifier
#>  - guide
#>   - ABC-101: 101
#>   - ABC-201: 201

# Now STUDYC is unnecessary because it can be reconstituted at will.
x %<>% select(-STUDYC)
x %>% itemize(STUDY, resolve(STUDY))
#> # A tibble: 2 × 2
#> # Groups:   STUDY, resolve(STUDY) [2]
#>   STUDY  `resolve(STUDY)`
#>   <dvec> <clfac>         
#> 1 101    ABC-101         
#> 2 201    ABC-201         
```
