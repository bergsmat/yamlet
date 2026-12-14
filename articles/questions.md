# How Do I …

Here we present a collection of questions along with some provisional
answers. We anticipate that many can be answered using a shared example.
What follows is a minimal pharmacometric dataset, where each record is
an event from a drug trial. Event types are either doses (`EVID == 1`)
or observations of drug concentration in the test subject’s blood plasma
(`EVID == 2`).

## Document the columns controlling sort order and uniqueness

See the help for
[`decorate_groups()`](https://bergsmat.github.io/yamlet/help/decorate_groups).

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

    Source: local data frame [8 x 9]
    Groups:  SUBJID TIME EVID
    NAs: 0
    duplicates: 0
    unsorted: 0
