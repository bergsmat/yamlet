# Coerce to Categorical

Coerce to categorical. Generic, with method
[`as_categorical.decorated`](https://bergsmat.github.io/yamlet/reference/as_categorical.decorated.md),
which coerces (elements of) 'decorated' to categorical. See examples.
Briefly, a continuous variable with units (and a small set of existing
values) is converted to a factor-ready variable.

## Usage

``` r
as_categorical(x, ...)
```

## Arguments

- x:

  object passed to methods

- ...:

  passed to methods

## See also

Other as_categorical:
[`as_categorical.decorated()`](https://bergsmat.github.io/yamlet/reference/as_categorical.decorated.md),
[`as_categorical.default()`](https://bergsmat.github.io/yamlet/reference/as_categorical.default.md),
[`as_categorical.dvec()`](https://bergsmat.github.io/yamlet/reference/as_categorical.dvec.md)

## Examples

``` r

# We load some packages.

library(magrittr)
library(tablet)
library(kableExtra)
#> 
#> Attaching package: ‘kableExtra’
#> The following object is masked from ‘package:tablet’:
#> 
#>     kbl
#> The following object is masked from ‘package:yamlet’:
#> 
#>     footnote
library(dplyr)
#> 
#> Attaching package: ‘dplyr’
#> The following object is masked from ‘package:kableExtra’:
#> 
#>     group_rows
#> The following objects are masked from ‘package:stats’:
#> 
#>     filter, lag
#> The following objects are masked from ‘package:base’:
#> 
#>     intersect, setdiff, setequal, union
library(tibble)

# We make some test data. 

x <- tribble(
~SUBJID,  ~STUDY, ~STUDYC,   ~AGE, ~SEX, ~WT, ~TIME, ~EVID, ~DOSE, ~DV,
'101-01', 101,    'ABC-101', 45,   0,    70,  0,     1,     12,     NA,
'101-01', 101,    'ABC-101', 45,   0,    70,  1,     0,     12,      1,
'101-02', 101,    'ABC-101', 50,   1,    75,  0,     1,     1.2,    NA,
'101-02', 101,    'ABC-101', 50,   1,    75,  2,     0,     1.2,    10,
'201-01', 201,    'ABC-201', 55,   1,    80,  0,     1,     2.4,    NA,
'201-01', 201,    'ABC-201', 55,   1,    80,  4,     0,     2.4,     5,
'201-02', 201,    'ABC-201', 35,   0,    65,  0,     1,     6,      NA,
'201-02', 201,    'ABC-201', 35,   0,    65,  8,     0,     6,       3
)
# We decorate it.

x %<>% decorate('

SUBJID: Subject Identifier
STUDY:  Study Identifier
STUDYC: Character Study Identifier
AGE:    [ Age, year ]
SEX:    [ Sex, [ Male: 1, Female: 0 ]]
WT:     [ Baseline Body Weight, kg ]
TIME:   [ Time Since First Dose, h ]
EVID:   [ Event Type, [ Observation: 0, Dose: 1 ]]
DOSE:   [ Dose Amount, mg ]
DV:     [ Drug Concentration, ng/mL ]

')
  
# Note that DOSE is continuous.

x$DOSE
#> [1] 12.0 12.0  1.2  1.2  2.4  2.4  6.0  6.0
#> attr(,"label")
#> [1] "Dose Amount"
#> attr(,"guide")
#> [1] "mg"

# Coercible to categorical.

x$DOSE %>% as_categorical
#> [1] 12.0 12.0  1.2  1.2  2.4  2.4  6.0  6.0
#> attr(,"label")
#> [1] "Dose Amount"
#> attr(,"guide")
#> attr(,"guide")$`1.2 mg`
#> [1] 1.2
#> 
#> attr(,"guide")$`2.4 mg`
#> [1] 2.4
#> 
#> attr(,"guide")$`6 mg`
#> [1] 6
#> 
#> attr(,"guide")$`12 mg`
#> [1] 12
#> 

# Below, we summarize it as categorical.

x %>% 
  filter(EVID == 0) %>%
  as_categorical(DOSE) %>%
  resolve %>% 
  group_by(STUDYC) %>%
  select(STUDYC, DOSE, AGE, SEX, WT) %>%
  tablet(Missing ~ NULL) %>% 
  as_kable %>%
  kable_classic
#> <table class=" lightable-classic" style="font-family: &quot;Arial Narrow&quot;, &quot;Source Sans Pro&quot;, sans-serif; margin-left: auto; margin-right: auto;">
#>  <thead>
#>   <tr>
#>    <th style="text-align:left;">   </th>
#>    <th style="text-align:left;"> ABC-101<br>(N = 2) </th>
#>    <th style="text-align:left;"> ABC-201<br>(N = 2) </th>
#>    <th style="text-align:left;"> All<br>(N = 4) </th>
#>   </tr>
#>  </thead>
#> <tbody>
#>   <tr grouplength="4"><td colspan="4" style="border-bottom: 1px solid;"><strong>Dose Amount</strong></td></tr>
#> <tr>
#>    <td style="text-align:left;padding-left: 2em;" indentlevel="1"> 1.2 mg </td>
#>    <td style="text-align:left;"> 1 (50%) </td>
#>    <td style="text-align:left;"> NA </td>
#>    <td style="text-align:left;"> 1 (25%) </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;padding-left: 2em;" indentlevel="1"> 2.4 mg </td>
#>    <td style="text-align:left;"> NA </td>
#>    <td style="text-align:left;"> 1 (50%) </td>
#>    <td style="text-align:left;"> 1 (25%) </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;padding-left: 2em;" indentlevel="1"> 6 mg </td>
#>    <td style="text-align:left;"> NA </td>
#>    <td style="text-align:left;"> 1 (50%) </td>
#>    <td style="text-align:left;"> 1 (25%) </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;padding-left: 2em;" indentlevel="1"> 12 mg </td>
#>    <td style="text-align:left;"> 1 (50%) </td>
#>    <td style="text-align:left;"> NA </td>
#>    <td style="text-align:left;"> 1 (25%) </td>
#>   </tr>
#>   <tr grouplength="2"><td colspan="4" style="border-bottom: 1px solid;"><strong>Age (year)</strong></td></tr>
#> <tr>
#>    <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (SD) </td>
#>    <td style="text-align:left;"> 47.5 (3.54) </td>
#>    <td style="text-align:left;"> 45 (14.1) </td>
#>    <td style="text-align:left;"> 46.2 (8.54) </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (range) </td>
#>    <td style="text-align:left;"> 47.5 (45, 50) </td>
#>    <td style="text-align:left;"> 45 (35, 55) </td>
#>    <td style="text-align:left;"> 47.5 (35, 55) </td>
#>   </tr>
#>   <tr grouplength="2"><td colspan="4" style="border-bottom: 1px solid;"><strong>Sex</strong></td></tr>
#> <tr>
#>    <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Male </td>
#>    <td style="text-align:left;"> 1 (50%) </td>
#>    <td style="text-align:left;"> 1 (50%) </td>
#>    <td style="text-align:left;"> 2 (50%) </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Female </td>
#>    <td style="text-align:left;"> 1 (50%) </td>
#>    <td style="text-align:left;"> 1 (50%) </td>
#>    <td style="text-align:left;"> 2 (50%) </td>
#>   </tr>
#>   <tr grouplength="2"><td colspan="4" style="border-bottom: 1px solid;"><strong>Baseline Body Weight (kg)</strong></td></tr>
#> <tr>
#>    <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Mean (SD) </td>
#>    <td style="text-align:left;"> 72.5 (3.54) </td>
#>    <td style="text-align:left;"> 72.5 (10.6) </td>
#>    <td style="text-align:left;"> 72.5 (6.45) </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;padding-left: 2em;" indentlevel="1"> Median (range) </td>
#>    <td style="text-align:left;"> 72.5 (70, 75) </td>
#>    <td style="text-align:left;"> 72.5 (65, 80) </td>
#>    <td style="text-align:left;"> 72.5 (65, 80) </td>
#>   </tr>
#> </tbody>
#> </table>
  
```
