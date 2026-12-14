# Resolve Guide

Resolves implicit usage of default key 'guide' to explicit usage.
Generic, with methods
[`resolve.decorated`](https://bergsmat.github.io/yamlet/reference/resolve.decorated.md)
and
[`resolve.dvec`](https://bergsmat.github.io/yamlet/reference/resolve.dvec.md).
This function creates title attributes for continuous variables by
concatenating labels and units. It converts factor-like variables to
classified factors, remembering the mapping between levels and labels.

## Usage

``` r
resolve(x, ...)
```

## Arguments

- x:

  object

- ...:

  passed arguments

## Value

same as x

## Details

For decorated data.frames, `resolve(x, scripted = TRUE)` flexibly
supports subscripts and superscripts for latex, html, and plotmath.
Labels and units will be parsed using "spork" rules
([`as_spork`](https://rdrr.io/pkg/spork/man/as_spork.html)).

- `_` precedes a subscript.

- `^` precedes a superscript.

- `.` is used to force the termination of either a superscript or a
  subscript where necessary.

- Units should generally be written using `*`, `/`, and `^`; e.g.
  `kg*m^2/s^2`.

- A literal backslash followed by `n` represents a newline.

- Greek letters are represented by their names, except where names are
  enclosed in backticks.

- Special characters mentioned above may be escaped with a backslash.

## See also

Other resolve:
[`resolve.classified()`](https://bergsmat.github.io/yamlet/reference/resolve.classified.md),
[`resolve.data.frame()`](https://bergsmat.github.io/yamlet/reference/resolve.data.frame.md),
[`resolve.decorated()`](https://bergsmat.github.io/yamlet/reference/resolve.decorated.md),
[`resolve.default()`](https://bergsmat.github.io/yamlet/reference/resolve.default.md),
[`resolve.dvec()`](https://bergsmat.github.io/yamlet/reference/resolve.dvec.md),
[`resolve.factor()`](https://bergsmat.github.io/yamlet/reference/resolve.factor.md)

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

# unresolved data displays conventionally:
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

# resolved data determines converts categoricals to factors ...
x %>% resolve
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

# and makes titles for continuous variables.
x %>% resolve %>% decorations(AGE, WT, TIME, AMT)
#> - AGE
#>  - label: Age
#>  - units: year
#>  - title: Age (year)
#> - WT
#>  - label: Baseline Body Weight
#>  - units: kg
#>  - title: Baseline Body Weight (kg)
#> - TIME
#>  - label: Time Since First Dose
#>  - units: h
#>  - title: Time Since First Dose (h)
#> - AMT
#>  - label: Dose Amount
#>  - units: mg
#>  - title: Dose Amount (mg)
```
