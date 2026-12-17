# How Do I … ?

Here we present a collection of questions along with some provisional
answers. We anticipate that many can be answered using a shared example.
What follows is a minimal pharmacometric dataset `x`, where each record
is an event from a drug trial. Event types are either doses
(`EVID == 1`) or observations of drug concentration in the test
subject’s blood plasma (`EVID == 0`). Two of these subjects have 24-hour
observations of systolic blood pressure, captured in `y`.

``` r

# packages 

library(yamlet)
```


    Attaching package: 'yamlet'

    The following object is masked from 'package:stats':

        filter

``` r

library(dplyr)
```


    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

``` r

library(magrittr)
library(tibble)
library(ggplot2)
library(wrangle)
library(tablet)
library(kableExtra)
```


    Attaching package: 'kableExtra'

    The following object is masked from 'package:tablet':

        kbl

    The following object is masked from 'package:dplyr':

        group_rows

    The following object is masked from 'package:yamlet':

        footnote

``` r

# example data

x <- tribble(
  ~SUBJID,  ~STUDY, ~STUDYC,   ~AGE, ~SEX, ~WT, ~TIME, ~EVID, ~AMT, ~DV,
  '101-01', 101,    'ABC-101',  45,   0,    70,  0,     1,     20,   NA,
  '101-01', 101,    'ABC-101',  45,   0,    70,  1,     0,     NA,    1,
  '101-02', 101,    'ABC-101',  50,   1,    75,  0,     1,     40,   NA,
  '101-02', 101,    'ABC-101',  50,   1,    75,  2,     0,     NA,   10,
  '201-01', 201,    'XYZ-201',  55,   1,    80,  0,     1,     20,   NA,
  '201-01', 201,    'XYZ-201',  55,   1,    80,  4,     0,     NA,    5,
  '201-02', 201,    'XYZ-201',  35,   0,    65,  0,     1,     40,   NA,
  '201-02', 201,    'XYZ-201',  35,   0,    65,  8,     0,     NA,    3
)

# example decorations

x %<>% decorate('

SUBJID: Subject Identifier
STUDY:  Study Identifier
STUDYC: Study Identifier
AGE:    [ Age, year ]
SEX:    [ Sex, [ Male: 1, Female: 0 ]]
WT:     [ Baseline Body Weight, kg ]
TIME:   [ Time Since First Dose, h ]
EVID:   [ Event Type, [ Observation: 0, Dose: 1, Other: 2]]
AMT:    [ Dose Amount, mg ]
DV:     [ Drug Concentration, ng/mL ]

')

# blood pressure data

y <- tribble(
  ~SUBJID,  ~STUDY, ~STUDYC,    ~AGE, ~SEX, ~WT, ~TIME, ~EVID, ~AMT, ~DV,
  '201-01', 201,    'XYZ-201',  55,   1,    80,  4,     0,     NA,    130,
  '201-02', 201,    'XYZ-201',  35,   0,    65,  8,     0,     NA,    120
)
```

## Document the columns controlling sort order and uniqueness

See the help for
[decorate_groups()](https://bergsmat.github.io/yamlet/help/decorate_groups).

- [`decorate_groups()`](https://bergsmat.github.io/yamlet/reference/decorate_groups.md)
  lets you name one or more columns whose interaction ought to be unique
  for each row. Often it makes sense to sort or arrange the data.frame
  by these columns.
- [`decorations_groups()`](https://bergsmat.github.io/yamlet/reference/decorations_groups.md)
  queries these columns.
- [`group_by_decorations()`](https://bergsmat.github.io/yamlet/reference/group_by_decorations.md)
  applies the grouping columns, e.g.  to allow tests of completeness,
  uniqueness, and sort order.

``` r

x %>% decorate_groups(SUBJID, TIME, EVID) %>% decorations_groups
```

    [1] "SUBJID" "TIME"   "EVID"  

``` r

x %>% decorate_groups(SUBJID, TIME, EVID) %>% group_by_decorations %>% status
```

    Source: local data frame [8 x 10]
    Groups:  SUBJID TIME EVID
    NAs: 0
    duplicates: 0
    unsorted: 0

## Write and read gzipped data

Big data? Compress it when saving by [adding
.gz](https://bergsmat.github.io/yamlet/help/io_csv.data.frame) to the
file name, e.g.

- `x %>% io_csv('file.csv.gz')` or equivalently
- `x %>% io_csv('file.csv', gz = TRUE)`.

The yaml file will not be compressed. For reading the result, use

- `x <- io_csv('file.csv.gz')` or
- `x <- io_csv('file.csv', gz = TRUE)`.

Also fine to gzip either or both files with third-party tools, since R
auto-detects and silently reads gzip format. Pass connections for total
control of name and compression:

- `x %>% io_csv( gzfile("file.csv"), meta = gzfile("file.yaml"))`.

## Disambiguate data and environment objects in modify()

[modify()](https://bergsmat.github.io/yamlet/help/modify.default)
distinguishes `.data` and `.env`, just as
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) does. If
a name is present both in a variable’s attributes and in the global
environment, you can choose among them.

``` r

label <- 'Protocol'
x %>% decorations(STUDY)
```

    - STUDY
     - label: Study Identifier

``` r

x %>% modify(STUDY, title = label) %>% decorations(STUDY)
```

    - STUDY
     - label: Study Identifier
     - title: Study Identifier

``` r

x %>% modify(STUDY, title = .env$label) %>% decorations(STUDY)
```

    - STUDY
     - label: Study Identifier
     - title: Protocol

## Combine decorated datasets

[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
will combine two data.frames, preserving the decorations. If decorations
are in conflict, it takes the first-available and gives a warning. For
list-like decorations (e.g. guides) it concatenates the lists, removing
duplicate items.

``` r

# notice that y has no decorations

y %>% decorations
```

    - SUBJID:
    - STUDY:
    - STUDYC:
    - AGE:
    - SEX:
    - WT:
    - TIME:
    - EVID:
    - AMT:
    - DV: 

``` r

# actually, we can decorate y using x!

y %>% decorate(x) %>% decorations # no additional rows
```

    - SUBJID
     - label: Subject Identifier
    - STUDY
     - label: Study Identifier
    - STUDYC
     - label: Study Identifier
    - AGE
     - label: Age
     - guide: year
    - SEX
     - label: Sex
     - guide
      - Male: 1
      - Female: 0
    - WT
     - label: Baseline Body Weight
     - guide: kg
    - TIME
     - label: Time Since First Dose
     - guide: h
    - EVID
     - label: Event Type
     - guide
      - Observation: 0
      - Dose: 1
      - Other: 2
    - AMT
     - label: Dose Amount
     - guide: mg
    - DV
     - label: Drug Concentration
     - guide: ng/mL

``` r

# we can bind x and y to combine rows and decorations

x %>% bind_rows(y) %>% resolve
```

    # A tibble: 10 × 10
       SUBJID STUDY  STUDYC  AGE    SEX     WT     TIME   EVID        AMT    DV
       <dvec> <dvec> <dvec>  <dvec> <clfac> <dvec> <dvec> <clfac>     <dvec> <dvec>
     1 101-01 101    ABC-101 45     Female  70     0      Dose        20      NA
     2 101-01 101    ABC-101 45     Female  70     1      Observation NA       1
     3 101-02 101    ABC-101 50     Male    75     0      Dose        40      NA
     4 101-02 101    ABC-101 50     Male    75     2      Observation NA      10
     5 201-01 201    XYZ-201 55     Male    80     0      Dose        20      NA
     6 201-01 201    XYZ-201 55     Male    80     4      Observation NA       5
     7 201-02 201    XYZ-201 35     Female  65     0      Dose        40      NA
     8 201-02 201    XYZ-201 35     Female  65     8      Observation NA       3
     9 201-01 201    XYZ-201 55     Male    80     4      Observation NA     130
    10 201-02 201    XYZ-201 35     Female  65     8      Observation NA     120   

``` r

# if y has conflicting decorations, those in x take precedence

x %>% bind_rows(decorate(y, 'SEX: [ Sex, [ Female: 0, Male: 1]]')) %>% decorations(SEX)
```

    - SEX
     - label: Sex
     - guide
      - Male: 1
      - Female: 0

## Ghost-bind two datasets

You can use `bind_rows(x %>% slice(0), y)` such that you just get back
`y`, but with the column order and decorations of `x`. Useful when you
have an existing dataset that you need to imitate (but not include).

``` r

bind_rows(x %>% slice(0), rev(y)) %>% resolve
```

    # A tibble: 2 × 10
      SUBJID STUDY  STUDYC  AGE    SEX     WT     TIME   EVID        AMT    DV
      <dvec> <dvec> <dvec>  <dvec> <clfac> <dvec> <dvec> <clfac>     <dvec> <dvec>
    1 201-01 201    XYZ-201 55     Male    80     4      Observation NA     130
    2 201-02 201    XYZ-201 35     Female  65     8      Observation NA     120   

## Document labels and guides that differ by row groups

In the examples, `x` and `y` both have a DV column, but the meanings are
very different. Conditional decorations can account for the differences.
Here we provide each dataset a distinctive TYPE, and use that as a row
group identifier to disambiguate the conditional decorations.

``` r

z <- bind_rows(
  x %>% mutate(TYPE = ifelse(EVID == 1, 0, 1)),
  y %>% mutate(TYPE = 2)
)
z %<>% arrange(SUBJID, TIME, EVID, TYPE)

# now DV has two meanings, depending on TYPE.
# we (re)decorate.

z %<>% redecorate('
TYPE:   [ DV Type, [ Dose: 0, PK: 1, PD: 2 ]]
DV:     [
          label: [
            TYPE == 0: (Dose Record),
            TYPE == 1: Plasma Drug Concentration,
            TYPE == 2: Systolic Blood Pressure
          ],
          guide: [
            TYPE == 0: (Dose Record),
            TYPE == 1: ng/mL,
            TYPE == 2: 1/min
          ]
        ]
')

# now DV has ambiguous decorations

z %>% decorations(DV)
```

    - DV
     - label
      - TYPE == 0: (Dose Record)
      - TYPE == 1: Plasma Drug Concentration
      - TYPE == 2: Systolic Blood Pressure
     - guide
      - TYPE == 0: (Dose Record)
      - TYPE == 1: ng/mL
      - TYPE == 2: 1/min

``` r

# but the relevant decorations are "promoted"
# when data is filtered to one condition
# essential skill for plotting!

z %>% filter(TYPE == 2) %>% decorations(DV)
```

    - DV
     - label: Systolic Blood Pressure
     - guide: 1/min

## Generate decodes for codes

The combined dataset above gives us a chance to illustrate useful data
reduction using [mimic()](https://bergsmat.github.io/yamlet/help/mimic).
STUDYC is really just text labels (decodes) for the integer values in
STUDY. These can be given once, as decorations, saving a whole column at
very little cost.

``` r

z %<>% mutate(STUDY = STUDY %>% mimic(STUDYC)) %>% select(-STUDYC)
z
```

    # A tibble: 10 × 10
       SUBJID STUDY  AGE    SEX    WT     TIME   EVID   AMT    DV     TYPE
       <dvec> <dvec> <dvec> <dvec> <dvec> <dvec> <dvec> <dvec> <dvec> <dvec>
     1 101-01 101    45     0      70     0      1      20      NA    0
     2 101-01 101    45     0      70     1      0      NA       1    1
     3 101-02 101    50     1      75     0      1      40      NA    0
     4 101-02 101    50     1      75     2      0      NA      10    1
     5 201-01 201    55     1      80     0      1      20      NA    0
     6 201-01 201    55     1      80     4      0      NA       5    1
     7 201-01 201    55     1      80     4      0      NA     130    2
     8 201-02 201    35     0      65     0      1      40      NA    0
     9 201-02 201    35     0      65     8      0      NA       3    1
    10 201-02 201    35     0      65     8      0      NA     120    2     

``` r

z %>% resolve
```

    # A tibble: 10 × 10
       SUBJID STUDY   AGE    SEX     WT     TIME   EVID        AMT    DV     TYPE
       <dvec> <clfac> <dvec> <clfac> <dvec> <dvec> <clfac>     <dvec> <dvec> <clfac>
     1 101-01 ABC-101 45     Female  70     0      Dose        20      NA    Dose
     2 101-01 ABC-101 45     Female  70     1      Observation NA       1    PK
     3 101-02 ABC-101 50     Male    75     0      Dose        40      NA    Dose
     4 101-02 ABC-101 50     Male    75     2      Observation NA      10    PK
     5 201-01 XYZ-201 55     Male    80     0      Dose        20      NA    Dose
     6 201-01 XYZ-201 55     Male    80     4      Observation NA       5    PK
     7 201-01 XYZ-201 55     Male    80     4      Observation NA     130    PD
     8 201-02 XYZ-201 35     Female  65     0      Dose        40      NA    Dose
     9 201-02 XYZ-201 35     Female  65     8      Observation NA       3    PK
    10 201-02 XYZ-201 35     Female  65     8      Observation NA     120    PD     

## View code-decode matches

An easy way to verify code-decode matches is with
[`wrangle::enumerate()`](https://rdrr.io/pkg/wrangle/man/enumerate.html)
(or [`itemize()`](https://rdrr.io/pkg/wrangle/man/itemize.html)). Notice
that `STUDYC` is reconstituted on-the-fly.

``` r

z %>% enumerate(STUDY, STUDYC = resolve(STUDY))
```

    # A tibble: 2 × 3
    # Groups:   STUDY [2]
      STUDY  STUDYC  count
      <dvec> <clfac> <int>
    1 101    ABC-101     4
    2 201    XYZ-201     6

## Generate codes for decodes

Above, we saw that
[`mimic()`](https://bergsmat.github.io/yamlet/reference/mimic.md)
generates decodes for an existing code-like variable. In contrast,
[codify()](https://bergsmat.github.io/yamlet/help/codify) generates
codes for an existing decode-like variable. Here, we convert character
`SUBJID` to integer, without loss of information. `offset` is arbitrary,
and included here for heuristic value.

``` r

z %<>% mutate(SUBJID = codify(SUBJID, offset = 1000))
# z$SUBJID %<>% codify(offset = 1000) # cleaner

z %>% itemize(SUBJID, DECODE = resolve(SUBJID))
```

    # A tibble: 4 × 2
    # Groups:   SUBJID, DECODE [4]
      SUBJID DECODE
      <dvec> <clfac>
    1 1001   101-01
    2 1002   101-02
    3 1003   201-01
    4 1004   201-02 

## Treat a continuous variable as categorical

In our dataset, AMT is a continuous variable. But since it consists of a
small number of discrete values, it could be used categorically, e.g. to
stratify a demographics table. We illustrate using
[as_categorical()](https://bergsmat.github.io/yamlet/help/as_categorical).

``` r

demog <- x %>% 
  filter(EVID == 1) %>% 
  group_by(SUBJID) %>% 
  constant %>% 
  select(-c(EVID, DV, STUDY, TIME, STUDYC))

demog
```

    # A tibble: 4 × 5
    # Groups:   SUBJID [4]
      SUBJID AGE    SEX    WT     AMT
      <dvec> <dvec> <dvec> <dvec> <dvec>
    1 101-01 45     0      70     20
    2 101-02 50     1      75     40
    3 201-01 55     1      80     20
    4 201-02 35     0      65     40    

``` r

demog %>% decorations(AMT)
```

    - AMT
     - label: Dose Amount
     - guide: mg

``` r

demog %<>% as_categorical(AMT)
demog %>% decorations(AMT)
```

    - AMT
     - label: Dose Amount
     - guide
      - 20 mg: 20
      - 40 mg: 40

``` r

demog %>%
  group_by(AMT) %>%
  select(AMT, AGE, SEX, WT) %>%
  resolve %>%
  tablet(Missing ~ NULL) %>%
  as_kable %>%
  kable_classic
```

[TABLE]

## Replace column names with titles

[modify()](https://bergsmat.github.io/yamlet/help/modify) lets you
manipulate attributes collectively, in an environment where the column
name is available as `name`. We take advantage of this to make simple
summary tables with more-informative headers, calculated from the
attributes.

``` r

x %>%
  group_by(SUBJID) %>%
  constant %>%
  mutate(STUDY = STUDY %>% mimic(STUDYC)) %>%
  group_by(STUDY) %>%
  select(STUDY, AGE, WT) %>%
  summarize(
    AGE = mean(AGE) %>% signif(3), 
    WT = mean(WT) %>% signif(3),
    N = n()
  ) %>%
  decorate(x) %>%
  resolve %>%
  modify(-STUDY, -N, name = title) %>% 
  modify(STUDY, name = label) %>%
  kbl %>%
  kable_classic
```

| Study Identifier | Age (year) | Baseline Body Weight (kg) |   N |
|:-----------------|-----------:|--------------------------:|----:|
| ABC-101          |       47.5 |                      72.5 |   2 |
| XYZ-201          |       45.0 |                      72.5 |   2 |

## Pre-specify plot aesthetics

Just like you can include a list of decodes in your decorations, you can
include a list of colors also! This also holds for any other attribute
that ggplot supports. ggplot will respect these choices when plotting a
decorated data.frame. This means you can ensure that TRT1 gets “red”
“dashed line” in all your plots, regardless how many treatments are in
that particular plot. See [Specify Plot
Aesthetics](https://bergsmat.github.io/yamlet/articles/plot-aesthetics.md).

## Remove decorations from a dataset

`x %>% modify(guide = NULL)`: removes all guides from all variables.
`x %>% modify(SEX, EVID, guide = NULL)` removes guides from just the
indicated variables. All the dplyr conventions work, such as
`modify(-EVID, guide = NULL)` removes guide from all variables except
`EVID`. Same applies for labels, etc. Use
[undecorate(x)](https://bergsmat.github.io/yamlet/help/undecorate) to
remove all but the most basic attributes.

## Include names of Greek letters in decorations

`x %>% resolve(scripted = TRUE)` converts names of Greek letters to
symbols. If you want the literal name, say `alpha`, you need to put it
in backticks. Note well: If it is standalone (not embedded in a longer
expression) you need outer quotes around the backticks: `` "`alpha`" ``.
See [Easy Subscripts and
Superscripts](https://bergsmat.github.io/yamlet/articles/scripted-html.md).

## Drop unused levels from list-like decorations

You can use
[drop_unused()](https://bergsmat.github.io/yamlet/help/drop_unused) as
illustrated.

``` r

x%$% EVID %>% attr('guide')
```

    $Observation
    [1] 0

    $Dose
    [1] 1

    $Other
    [1] 2

``` r

x%$% EVID %>% drop_unused %>% attr('guide')
```

    $Observation
    [1] 0

    $Dose
    [1] 1

``` r

x %>% drop_unused %>% decorations(EVID)
```

    - EVID
     - label: Event Type
     - guide
      - Observation: 0
      - Dose: 1

``` r

x %>% resolve %>% drop_unused %>% decorations(EVID)
```

    - EVID
     - label: Event Type
     - codelist
      - 0: Observation
      - 1: Dose

## Make NA an actual value in a table

If you want NA to be an actual value in your table, you need to do
`x %>% resolve(exclude = NULL)`.

``` r

# Here we introduce an NA value of a categorical value.
# Then we redecorate to make NA a recognized level (label optional).
# resolve(exclude = NULL) makes it show up as a separate row.

x %>%
  group_by(SUBJID) %>%
  constant %>%
  mutate(SEX = case_when(SUBJID == '101-01' ~ NA, TRUE ~ SEX)) %>%
  redecorate('SEX: [ Sex, [ Female: 0, Male: 1, Unreported: NA ]]') %>%
  group_by(STUDY) %>%
  select(STUDY, AGE, WT, SEX) %>%
  resolve(exclude = NULL) %>%
  tablet(Missing ~ NULL) %>%
  as_kable %>%
  kable_classic
```

[TABLE]

## Add a guide level to a categorical variable

Perhaps the simplest way to add a guide level is to operate on the
attribute directly.

``` r

x %>% decorations(EVID)
```

    - EVID
     - label: Event Type
     - guide
      - Observation: 0
      - Dose: 1
      - Other: 2

``` r

x %>% 
  modify(EVID, guide = c(guide, list(`Dose-Reset` = 4))) %>%
  decorations(EVID)
```

    - EVID
     - label: Event Type
     - guide
      - Observation: 0
      - Dose: 1
      - Other: 2
      - Dose-Reset: 4

## Reorder guide levels

The guide attribute is a list. Reorder it with
[reorder.list()](https://bergsmat.github.io/yamlet/help/reorder.list)
using the same syntax as
[`dplyr::select()`](https://dplyr.tidyverse.org/reference/select.html).
Use the actual values for un-named elements, if any. You may need
backticks to treat a value as a name.

``` r

x %<>% modify(EVID, guide = c(guide, list(4)))
attr(x$EVID, 'guide')
```

    $Observation
    [1] 0

    $Dose
    [1] 1

    $Other
    [1] 2

    [[4]]
    [1] 4

``` r

attr(x$EVID, 'guide') %<>% reorder(`4`, everything())
attr(x$EVID, 'guide') %>% class
```

    [1] "list"

## Coerce `haven` input to natural type

Note well: xpt format (as in haven::read_xpt, maybe also read_sas) often
stores SUBJID as character, even though it usually has the content of an
integer. This can lead to errors using
[`bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html) on
decorated data.frames. Try `x$SUBJID %<>% type.convert(as.is=TRUE)`.
