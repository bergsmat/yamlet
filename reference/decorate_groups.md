# Capture Groups as Decorations

Captures groups as decorations. Generic, with method
[`decorate_groups.data.frame`](https://bergsmat.github.io/yamlet/reference/decorate_groups.data.frame.md),
which creates a sequentially-valued integer attribute with name 'groups'
for each corresponding column (after clearing all such existing
designations). It is an error if not all such columns are present.
Defaults to `groups(x)`. If no columns are specified and x has no
groups, x is returned with any existing column-level 'groups' attributes
removed.

## Usage

``` r
decorate_groups(x, ...)
```

## Arguments

- x:

  object of dispatch

- ...:

  passed

## See also

Other decorate_groups:
[`decorate_groups.data.frame()`](https://bergsmat.github.io/yamlet/reference/decorate_groups.data.frame.md),
[`decorations_groups()`](https://bergsmat.github.io/yamlet/reference/decorations_groups.md),
[`decorations_groups.data.frame()`](https://bergsmat.github.io/yamlet/reference/decorations_groups.data.frame.md),
[`group_by_decorations()`](https://bergsmat.github.io/yamlet/reference/group_by_decorations.md),
[`group_by_decorations.data.frame()`](https://bergsmat.github.io/yamlet/reference/group_by_decorations.data.frame.md)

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
AGE:    [ Age, year ]
SEX:    [ Sex, [ Male: 1, Female: 0 ]]
WT:     [ Baseline Body Weight, kg ]
TIME:   [ Time Since First Dose, h ]
EVID:   [ Event Type, [ Observation: 0, Dose: 1 ]]
AMT:    [ Dose Amount, mg ]
DV:     [ Drug Concentration, ng/mL ]

')

# We wish to declare that this data is grouped by
# SUBJID, TIME, and EVID

x %<>% decorate_groups(SUBJID, TIME, EVID)

# We verify the groups.

x %>% decorations_groups
#> [1] "SUBJID" "TIME"   "EVID"  

# We test the groups

x %>% group_by_decorations %>% status
#> Source: local data frame [8 x 9]
#> Groups:  SUBJID TIME EVID 
#> NAs: 0
#> duplicates: 0
#> unsorted: 0
#> 
```
