# Redecorate a List-like Object

Redecorates a list-like object. Like
[`decorate`](https://bergsmat.github.io/yamlet/reference/decorate.md),
but `overwrite` defaults to TRUE. Generic, with method
[`redecorate.default`](https://bergsmat.github.io/yamlet/reference/redecorate.default.md).
If decorations not supplied, and attempt will be made to redecorate with
existing decorations, if any.

## Usage

``` r
redecorate(x, ...)
```

## Arguments

- x:

  object

- ...:

  passed arguments

## Details

Caution: `overwrite` *defaults* to TRUE, but this value is not
`enforced` at the code level. Thus it is possible (though perhaps
pointless) to override it.

## See also

Other redecorate:
[`redecorate.default()`](https://bergsmat.github.io/yamlet/reference/redecorate.default.md)

## Examples

``` r

library(tibble)
library(magrittr)
library(ggplot2)

# We create some sample data and decorate it.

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
DV:     [ Plasma Drug Concentration, ng/mL ]

')

# Suppose we notice that "Plasma Drug Concentration" is
# too long for the y-axis label in a plot.  
# We shorten it on-the-fly:

x %>%
  redecorate('DV: Drug Concentration') %>%
  filter(EVID == 0) %>%
  resolve %>%
  ggplot(aes(TIME, DV, color = SEX)) + 
  geom_point() +
  theme_bw()


# Notice that the guide for DV is undisturbed.
# If you need to start over, try undecorate() first.

```
