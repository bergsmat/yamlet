# Export Resolved Table

Exports a documented table. "Desolves" attributes to standard form, then
writes data and metadata to storage. A short-cut for
`(io_csv(desolve(x))`.

## Usage

``` r
# S3 method for class 'decorated'
io_res(x, file = "", ...)
```

## Arguments

- x:

  decorated; passed to
  [`io_csv.data.frame`](https://bergsmat.github.io/yamlet/reference/io_csv.data.frame.md)

- file:

  passed to
  [`io_csv.data.frame`](https://bergsmat.github.io/yamlet/reference/io_csv.data.frame.md)

- ...:

  passed to
  [`io_csv.character`](https://bergsmat.github.io/yamlet/reference/io_csv.character.md)
  and
  [`desolve.decorated`](https://bergsmat.github.io/yamlet/reference/desolve.decorated.md)

## Value

decorated (invisible)

## See also

Other io:
[`io_csv()`](https://bergsmat.github.io/yamlet/reference/io_csv.md),
[`io_csv.character()`](https://bergsmat.github.io/yamlet/reference/io_csv.character.md),
[`io_csv.data.frame()`](https://bergsmat.github.io/yamlet/reference/io_csv.data.frame.md),
[`io_res()`](https://bergsmat.github.io/yamlet/reference/io_res.md),
[`io_res.character()`](https://bergsmat.github.io/yamlet/reference/io_res.character.md),
[`io_table()`](https://bergsmat.github.io/yamlet/reference/io_table.md),
[`io_table.character()`](https://bergsmat.github.io/yamlet/reference/io_table.character.md),
[`io_table.data.frame()`](https://bergsmat.github.io/yamlet/reference/io_table.data.frame.md),
[`io_yamlet()`](https://bergsmat.github.io/yamlet/reference/io_yamlet.md),
[`io_yamlet.character()`](https://bergsmat.github.io/yamlet/reference/io_yamlet.character.md),
[`io_yamlet.data.frame()`](https://bergsmat.github.io/yamlet/reference/io_yamlet.data.frame.md),
[`io_yamlet.yamlet()`](https://bergsmat.github.io/yamlet/reference/io_yamlet.yamlet.md)

## Examples

``` r
library(magrittr)
file <- system.file(package = 'yamlet', 'extdata','quinidine.csv')
x <- io_res(file)
tmp <- tempfile(fileext = '.csv')
io_res(x, tmp)
a <- io_csv(tmp, source = FALSE)
b <- io_csv(file, source = FALSE)
stopifnot(identical(a, b))
```
