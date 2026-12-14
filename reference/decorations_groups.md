# Retrieve Groups Decorations

Recovers groups decorations. Generic, with method
[`decorations_groups.data.frame`](https://bergsmat.github.io/yamlet/reference/decorations_groups.data.frame.md).
Extracts groups from decorations attributes named "groups".

## Usage

``` r
decorations_groups(x, ...)
```

## Arguments

- x:

  object of dispatch

- ...:

  passed

## See also

Other decorate_groups:
[`decorate_groups()`](https://bergsmat.github.io/yamlet/reference/decorate_groups.md),
[`decorate_groups.data.frame()`](https://bergsmat.github.io/yamlet/reference/decorate_groups.data.frame.md),
[`decorations_groups.data.frame()`](https://bergsmat.github.io/yamlet/reference/decorations_groups.data.frame.md),
[`group_by_decorations()`](https://bergsmat.github.io/yamlet/reference/group_by_decorations.md),
[`group_by_decorations.data.frame()`](https://bergsmat.github.io/yamlet/reference/group_by_decorations.data.frame.md)

## Examples

``` r
example(decorate_groups)
#> 
#> dcrt_g> library(tibble)
#> 
#> dcrt_g> library(magrittr)
#> 
#> dcrt_g> library(dplyr)
#> 
#> dcrt_g> library(wrangle)
#> 
#> dcrt_g> # We create some sample data, and decorate it.
#> dcrt_g> 
#> dcrt_g> x <- tribble(
#> dcrt_g+   ~SUBJID,  ~STUDY, ~AGE, ~SEX, ~WT, ~TIME, ~EVID, ~AMT, ~DV,
#> dcrt_g+   '101-01', 101,    45,   0,    70,  0,     1,     20,   NA,
#> dcrt_g+   '101-01', 101,    45,   0,    70,  1,     0,     NA,    1,
#> dcrt_g+   '101-02', 101,    50,   1,    75,  0,     1,     20,   NA,
#> dcrt_g+   '101-02', 101,    50,   1,    75,  2,     0,     NA,   10,
#> dcrt_g+   '201-01', 201,    55,   1,    80,  0,     1,     20,   NA,
#> dcrt_g+   '201-01', 201,    55,   1,    80,  4,     0,     NA,    5,
#> dcrt_g+   '201-02', 201,    35,   0,    65,  0,     1,     20,   NA,
#> dcrt_g+   '201-02', 201,    35,   0,    65,  8,     0,     NA,    3
#> dcrt_g+ )
#> 
#> dcrt_g> x %<>% decorate('
#> dcrt_g+ 
#> dcrt_g+ SUBJID: Subject Identifier
#> dcrt_g+ STUDY:  Study Identifier
#> dcrt_g+ AGE:    [ Age, year ]
#> dcrt_g+ SEX:    [ Sex, [ Male: 1, Female: 0 ]]
#> dcrt_g+ WT:     [ Baseline Body Weight, kg ]
#> dcrt_g+ TIME:   [ Time Since First Dose, h ]
#> dcrt_g+ EVID:   [ Event Type, [ Observation: 0, Dose: 1 ]]
#> dcrt_g+ AMT:    [ Dose Amount, mg ]
#> dcrt_g+ DV:     [ Drug Concentration, ng/mL ]
#> dcrt_g+ 
#> dcrt_g+ ')
#> 
#> dcrt_g> # We wish to declare that this data is grouped by
#> dcrt_g> # SUBJID, TIME, and EVID
#> dcrt_g> 
#> dcrt_g> x %<>% decorate_groups(SUBJID, TIME, EVID)
#> 
#> dcrt_g> # We verify the groups.
#> dcrt_g> 
#> dcrt_g> x %>% decorations_groups
#> [1] "SUBJID" "TIME"   "EVID"  
#> 
#> dcrt_g> # We test the groups
#> dcrt_g> 
#> dcrt_g> x %>% group_by_decorations %>% status
#> Source: local data frame [8 x 9]
#> Groups:  SUBJID TIME EVID 
#> NAs: 0
#> duplicates: 0
#> unsorted: 0
#> 
```
