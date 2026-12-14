# Getting Started with Yamlet

## Introduction

In data science, it is easy for metadata to get separated from the
variables it describes. Yamlet provides a platform-neutral mechanism for
linking this metadata to the variables themselves. Disciplined use leads
to variables that remain well-described throughout – and outside of –
the original context.

In an R script (or similar), “decorating” a data.frame with yamlet-coded
text creates column attributes (labels, units, etc.) that generally
persist until removed. Saving to storage with
[`io_csv()`](https://bergsmat.github.io/yamlet/reference/io_csv.md),
creates the expected csv file, but also a companion yaml file with the
same base name. The yaml file stores the decorations in the same format
as the original text. Reading the file (also with
[`io_csv()`](https://bergsmat.github.io/yamlet/reference/io_csv.md))
recovers the data and reconstitutes the attributes.

## A first example

To illustrate, we create some sample data. What follows is a minimal
pharmacometric dataset, where each record is an event from a drug trial.
Event types are either doses (`EVID == 1`) or observations of drug
concentration in the test subject’s blood plasma (`EVID == 2`).

``` r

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
```

We need to capture the labels, units, and “decodes” for these columns.
How will future users (maybe us) know what the values of EVID mean? Or
the units of WT? We decorate the data.frame, and write it to storage.
Decorations consist of just a column label, or perhaps a comma-separated
list (in square brackets) consisting of a label and a guide. See
[`?yamlet`](https://bergsmat.github.io/yamlet/reference/yamlet.md) for
further details.

``` r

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

filename <- x %>% io_csv(tempfile(fileext = '.csv'))
```

Now we have all our data and metadata both in memory (as x) and in
storage, as a pair of files (one csv, one yaml). The function
[`io_csv()`](https://bergsmat.github.io/yamlet/reference/io_csv.md)
knows from argument context whether it should read or write. We pass
`filename` to get our data back, overwriting x with identical values
(unnecessary, but illustrative!).

``` r

x <- io_csv(filename)
```

Printing x works as expected. But `resolve(x)` converts
categorically-decorated variables to factors …

``` r

resolve(x)
```

      SUBJID STUDY AGE    SEX WT TIME        EVID AMT DV
    1 101-01   101  45 Female 70    0        Dose  20 NA
    2 101-01   101  45 Female 70    1 Observation  NA  1
    3 101-02   101  50   Male 75    0        Dose  20 NA
    4 101-02   101  50   Male 75    2 Observation  NA 10
    5 201-01   201  55   Male 80    0        Dose  20 NA
    6 201-01   201  55   Male 80    4 Observation  NA  5
    7 201-02   201  35 Female 65    0        Dose  20 NA
    8 201-02   201  35 Female 65    8 Observation  NA  3

… and creates useful titles for continuous variables, which can be
displayed with
[`decorations()`](https://bergsmat.github.io/yamlet/reference/decorations.md).

``` r

decorations(resolve(x))
```

    - SUBJID
     - label: Subject Identifier
    - STUDY
     - label: Study Identifier
    - AGE
     - label: Age
     - units: year
     - title: Age (year)
    - SEX
     - label: Sex
     - codelist
      - 1: Male
      - 0: Female
    - WT
     - label: Baseline Body Weight
     - units: kg
     - title: Baseline Body Weight (kg)
    - TIME
     - label: Time Since First Dose
     - units: h
     - title: Time Since First Dose (h)
    - EVID
     - label: Event Type
     - codelist
      - 0: Observation
      - 1: Dose
    - AMT
     - label: Dose Amount
     - units: mg
     - title: Dose Amount (mg)
    - DV
     - label: Drug Concentration
     - units: ng/mL
     - title: Drug Concentration (ng/mL)

Explicit decorations can simplify creation of well-documented,
consistent figures and tables. For instance, `ggplot` “knows” what to do
with them, so you don’t need separate (possibly conflicting) axis
labels.

``` r

x %>%
  filter(EVID == 0) %>%
  resolve %>%
  ggplot(aes(TIME, DV, color = SEX)) + 
  geom_point() +
  theme_bw()
```

![](yamlet_files/figure-html/dv-time-sex-1.png)

## Next steps

See [Yamlet Syntax](https://bergsmat.github.io/yamlet/help/yamlet) for
details on formatting metadata. See the [function
index](https://bergsmat.github.io/yamlet/html/00Index.md) to browse the
main functions.
