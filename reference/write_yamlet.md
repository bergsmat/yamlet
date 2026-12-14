# Write Yamlet

Writes yamlet to file. Similar to
[`io_yamlet.yamlet`](https://bergsmat.github.io/yamlet/reference/io_yamlet.yamlet.md)
but returns invisible storage format instead of invisible storage
location.

## Usage

``` r
write_yamlet(
  x,
  con = stdout(),
  eol = "\n",
  useBytes = FALSE,
  default_keys = getOption("yamlet_default_keys", list("label", "guide")),
  fileEncoding = getOption("encoding"),
  block = FALSE,
  ...
)
```

## Arguments

- x:

  something that can be coerced to class 'yamlet', like a yamlet object
  or a decorated data.frame

- con:

  passed to [`writeLines`](https://rdrr.io/r/base/writeLines.html)

- eol:

  end-of-line; passed to
  [`writeLines`](https://rdrr.io/r/base/writeLines.html) as `sep`

- useBytes:

  passed to [`writeLines`](https://rdrr.io/r/base/writeLines.html)

- default_keys:

  character: default keys for the first n anonymous members of each
  element

- fileEncoding:

  if `con` is character, passed to
  [`file`](https://rdrr.io/r/base/connections.html) as `encoding`

- block:

  whether to write block scalars

- ...:

  passed to
  [`as_yamlet`](https://bergsmat.github.io/yamlet/reference/as_yamlet.md)
  and to
  [`as.character.yamlet`](https://bergsmat.github.io/yamlet/reference/as.character.yamlet.md)

## Value

invisible character representation of yamlet (storage syntax)

## Examples

``` r
library(csv)
file <- system.file(package = 'yamlet', 'extdata','quinidine.csv')
meta <- system.file(package = 'yamlet', 'extdata','quinidine.yaml')
x <- as.csv(file)
y <- read_yamlet(meta)
x <- decorate(x, meta = y)
identical(x, decorate(file))
#> [1] TRUE
tmp <- tempfile()
write_yamlet(x, tmp)
stopifnot(identical(read_yamlet(meta), read_yamlet(tmp)))
```
