# Import Documented Table as Resolved

Imports a documented table and resolves ambiguous guide elements. A
wrapper for
[`io_csv.character`](https://bergsmat.github.io/yamlet/reference/io_csv.character.md)
that also reads associated yamlet metadata, if present, and applies it
as attributes. Invokes
[`resolve`](https://bergsmat.github.io/yamlet/reference/resolve.md) to
resolve ambiguity of 'guide' attribute, if possible. A short-cut for
`resolve(io_csv(x))`.

## Usage

``` r
# S3 method for class 'character'
io_res(x, ext = getOption("yamlet_extension", ".yaml"), ...)
```

## Arguments

- x:

  character file path; passed to
  [`io_csv.character`](https://bergsmat.github.io/yamlet/reference/io_csv.character.md)

- ext:

  extension for metadata equivalent of x

- ...:

  passed to
  [`io_csv.character`](https://bergsmat.github.io/yamlet/reference/io_csv.character.md)

## Value

decorated

## See also

Other io:
[`io_csv()`](https://bergsmat.github.io/yamlet/reference/io_csv.md),
[`io_csv.character()`](https://bergsmat.github.io/yamlet/reference/io_csv.character.md),
[`io_csv.data.frame()`](https://bergsmat.github.io/yamlet/reference/io_csv.data.frame.md),
[`io_res()`](https://bergsmat.github.io/yamlet/reference/io_res.md),
[`io_res.decorated()`](https://bergsmat.github.io/yamlet/reference/io_res.decorated.md),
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
x <- io_csv(file) %>% resolve
y <- io_res(file)
identical(x, y)
#> [1] TRUE
```
