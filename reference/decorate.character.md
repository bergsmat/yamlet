# Decorate Character

Treats `x` as a file path. By default, metadata is sought from a file
with the same base but the 'yaml' extension.

## Usage

``` r
# S3 method for class 'character'
decorate(
  x,
  meta = NULL,
  ...,
  read = getOption("yamlet_import", as.csv),
  ext = getOption("yamlet_extension", ".yaml")
)
```

## Arguments

- x:

  file path for table data

- meta:

  file path for corresponding yamlet metadata, or a yamlet object

- ...:

  passed to `read` (if accepted) and to
  [`as_yamlet.character`](https://bergsmat.github.io/yamlet/reference/as_yamlet.character.md)

- read:

  function or function name for reading x

- ext:

  file extension for metadata file, if relevant

## Value

class 'decorated' 'data.frame'

## See also

Other decorate:
[`as_decorated()`](https://bergsmat.github.io/yamlet/reference/as_decorated.md),
[`as_decorated.default()`](https://bergsmat.github.io/yamlet/reference/as_decorated.default.md),
[`decorate()`](https://bergsmat.github.io/yamlet/reference/decorate.md),
[`decorate.data.frame()`](https://bergsmat.github.io/yamlet/reference/decorate.data.frame.md),
[`decorate.list()`](https://bergsmat.github.io/yamlet/reference/decorate.list.md),
[`decorations()`](https://bergsmat.github.io/yamlet/reference/decorations.md),
[`decorations.data.frame()`](https://bergsmat.github.io/yamlet/reference/decorations.data.frame.md),
[`undecorate()`](https://bergsmat.github.io/yamlet/reference/undecorate.md),
[`undecorate.default()`](https://bergsmat.github.io/yamlet/reference/undecorate.default.md)

## Examples

``` r

# find data file
file <- system.file(package = 'yamlet', 'extdata','quinidine.csv')
file
#> [1] "/home/runner/work/_temp/Library/yamlet/extdata/quinidine.csv"

# find metadata file
meta <- system.file(package = 'yamlet', 'extdata','quinidine.yaml')
meta
#> [1] "/home/runner/work/_temp/Library/yamlet/extdata/quinidine.yaml"

# decorate with explicit metadata reference
a <- decorate(file, meta)

# rely on default metadata path
b <- decorate(file)

# in this case: same
stopifnot(identical(a, b))
```
