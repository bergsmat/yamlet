# Modify Attributes of Indicated Components

Modifies the attributes of indicated components. Generic, with method
[`modify.default`](https://bergsmat.github.io/yamlet/reference/modify.default.md).
Modifies the attributes of each indicated element (all elements by
default). Tries to assign the value of an expression to the supplied
label, with existing attributes and the object itself (.) available as
arguments. Gives a warning if the supplied label is considered reserved.
Intends to support anything with one or more non-empty names.

## Usage

``` r
modify(x, ...)
```

## Arguments

- x:

  object

- ...:

  passed arguments

## Value

same as x

## Details

The name of the component itself is available during assignments as
attribute 'name' (any pre-existing attribute 'name' is temporarily
masked). After all assignments are complete, the value of 'name' is
enforced at the object level. Thus, `modify()` expressions can modify
component names.

In effect, `modify()` is an iterating programming environment for
attributes (including column name), with those attributes and the data
itself available as inputs. Unlike
[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html),
neighboring columns are not visible during assignments. Data masking
works; see examples for
[`modify.default`](https://bergsmat.github.io/yamlet/reference/modify.default.md).

## See also

Other modify:
[`modify.default()`](https://bergsmat.github.io/yamlet/reference/modify.default.md),
[`named()`](https://bergsmat.github.io/yamlet/reference/named.md),
[`selected()`](https://bergsmat.github.io/yamlet/reference/selected.md),
[`selected.default()`](https://bergsmat.github.io/yamlet/reference/selected.default.md)

## Examples

``` r
library(tibble)
library(magrittr)
library(dplyr)
library(kableExtra)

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

x %>%
  select(-AMT) %>%                          # (non-informative)
  resolve %>%                               # render decodes, units
  modify(                                   # works with names, attributes
    AGE, WT, TIME, DV,                      # continuous vars
    name = paste0(name, ' (', units, ')')   # replace column name
  ) %>%
  kbl(booktabs = TRUE) %>%
  kable_classic
#> <table class=" lightable-classic" style="font-family: &quot;Arial Narrow&quot;, &quot;Source Sans Pro&quot;, sans-serif; margin-left: auto; margin-right: auto;">
#>  <thead>
#>   <tr>
#>    <th style="text-align:left;"> SUBJID </th>
#>    <th style="text-align:right;"> STUDY </th>
#>    <th style="text-align:right;"> AGE (year) </th>
#>    <th style="text-align:left;"> SEX </th>
#>    <th style="text-align:right;"> WT (kg) </th>
#>    <th style="text-align:right;"> TIME (h) </th>
#>    <th style="text-align:left;"> EVID </th>
#>    <th style="text-align:right;"> DV (ng/mL) </th>
#>   </tr>
#>  </thead>
#> <tbody>
#>   <tr>
#>    <td style="text-align:left;"> 101-01 </td>
#>    <td style="text-align:right;"> 101 </td>
#>    <td style="text-align:right;"> 45 </td>
#>    <td style="text-align:left;"> Female </td>
#>    <td style="text-align:right;"> 70 </td>
#>    <td style="text-align:right;"> 0 </td>
#>    <td style="text-align:left;"> Dose </td>
#>    <td style="text-align:right;"> NA </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;"> 101-01 </td>
#>    <td style="text-align:right;"> 101 </td>
#>    <td style="text-align:right;"> 45 </td>
#>    <td style="text-align:left;"> Female </td>
#>    <td style="text-align:right;"> 70 </td>
#>    <td style="text-align:right;"> 1 </td>
#>    <td style="text-align:left;"> Observation </td>
#>    <td style="text-align:right;"> 1 </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;"> 101-02 </td>
#>    <td style="text-align:right;"> 101 </td>
#>    <td style="text-align:right;"> 50 </td>
#>    <td style="text-align:left;"> Male </td>
#>    <td style="text-align:right;"> 75 </td>
#>    <td style="text-align:right;"> 0 </td>
#>    <td style="text-align:left;"> Dose </td>
#>    <td style="text-align:right;"> NA </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;"> 101-02 </td>
#>    <td style="text-align:right;"> 101 </td>
#>    <td style="text-align:right;"> 50 </td>
#>    <td style="text-align:left;"> Male </td>
#>    <td style="text-align:right;"> 75 </td>
#>    <td style="text-align:right;"> 2 </td>
#>    <td style="text-align:left;"> Observation </td>
#>    <td style="text-align:right;"> 10 </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;"> 201-01 </td>
#>    <td style="text-align:right;"> 201 </td>
#>    <td style="text-align:right;"> 55 </td>
#>    <td style="text-align:left;"> Male </td>
#>    <td style="text-align:right;"> 80 </td>
#>    <td style="text-align:right;"> 0 </td>
#>    <td style="text-align:left;"> Dose </td>
#>    <td style="text-align:right;"> NA </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;"> 201-01 </td>
#>    <td style="text-align:right;"> 201 </td>
#>    <td style="text-align:right;"> 55 </td>
#>    <td style="text-align:left;"> Male </td>
#>    <td style="text-align:right;"> 80 </td>
#>    <td style="text-align:right;"> 4 </td>
#>    <td style="text-align:left;"> Observation </td>
#>    <td style="text-align:right;"> 5 </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;"> 201-02 </td>
#>    <td style="text-align:right;"> 201 </td>
#>    <td style="text-align:right;"> 35 </td>
#>    <td style="text-align:left;"> Female </td>
#>    <td style="text-align:right;"> 65 </td>
#>    <td style="text-align:right;"> 0 </td>
#>    <td style="text-align:left;"> Dose </td>
#>    <td style="text-align:right;"> NA </td>
#>   </tr>
#>   <tr>
#>    <td style="text-align:left;"> 201-02 </td>
#>    <td style="text-align:right;"> 201 </td>
#>    <td style="text-align:right;"> 35 </td>
#>    <td style="text-align:left;"> Female </td>
#>    <td style="text-align:right;"> 65 </td>
#>    <td style="text-align:right;"> 8 </td>
#>    <td style="text-align:left;"> Observation </td>
#>    <td style="text-align:right;"> 3 </td>
#>   </tr>
#> </tbody>
#> </table>
```
