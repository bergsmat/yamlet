# Sort Decorations

Enforces canonical attribute order for class 'decorated'. Set of
default_keys will be augmented with all observed attribute names and
will be expanded or reduced as necessary for each data item.

## Usage

``` r
# S3 method for class 'decorated'
canonical(
  x,
  default_keys = getOption("yamlet_default_keys", list("label", "guide")),
  ...
)
```

## Arguments

- x:

  decorated

- default_keys:

  attribute names in preferred order

- ...:

  ignored

## Value

decorated

## See also

Other canonical:
[`canonical()`](https://bergsmat.github.io/yamlet/reference/canonical.md),
[`canonical.yamlet()`](https://bergsmat.github.io/yamlet/reference/canonical.yamlet.md)

## Examples

``` r
# make some decorated data
library(magrittr)
x <- data.frame(x = 1, y = 1, z = factor('a'))
x %<>% decorate('
x: [ guide: mm, desc: this, label: foo ]
"y": [ guide: bar, desc: other ]
')

# retrieve decorations: label not first!
decorations(x)
#> - x
#>  - guide: mm
#>  - desc: this
#>  - label: foo
#> - y
#>  - guide: bar
#>  - desc: other
#> - z: []

# sort label first by default
decorations(canonical(x))
#> - x
#>  - label: foo
#>  - guide: mm
#>  - desc: this
#> - y
#>  - guide: bar
#>  - desc: other
#> - z: []

# equivalent invocation
canonical(decorations(x))
#> - x
#>  - label: foo
#>  - guide: mm
#>  - desc: this
#> - y
#>  - guide: bar
#>  - desc: other
#> - z: []
```
