# Read Yamlet

Reads yamlet from file. Similar to
[`io_yamlet.character`](https://bergsmat.github.io/yamlet/reference/io_yamlet.character.md)
but also reads text fragments.

## Usage

``` r
read_yamlet(
  x,
  ...,
  default_keys = getOption("yamlet_default_keys", list("label", "guide"))
)
```

## Arguments

- x:

  file path for yamlet, or vector of yamlet in storage syntax

- ...:

  passed to
  [`as_yamlet`](https://bergsmat.github.io/yamlet/reference/as_yamlet.md)

- default_keys:

  character: default keys for the first n anonymous members of each
  element

## Value

yamlet: a named list with default keys applied

## Examples

``` r
library(csv)
file <- system.file(package = 'yamlet', 'extdata','quinidine.csv')
meta <- system.file(package = 'yamlet', 'extdata','quinidine.yaml')
x <- as.csv(file)
y <- read_yamlet(meta)
x <- decorate(x, meta = y)
stopifnot(identical(x, decorate(file)))
```
