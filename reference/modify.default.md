# Modify Attributes of Indicated Components

Modifies the attributes of each indicated element (all elements by
default). Tries to assign the value of an expression to the supplied
label, with existing attributes and the object itself (.) available as
arguments. Gives a warning if the supplied label is considered reserved.
Intends to support anything with one or more non-empty names.

## Usage

``` r
# Default S3 method
modify(
  x,
  ...,
  .reserved = getOption("yamlet_modify_reserved", c("class", "levels", "labels",
    "names"))
)
```

## Arguments

- x:

  object

- ...:

  indicated columns, or name-value pairs

- .reserved:

  reserved labels that warn on assignment

## Value

same class as x

## Details

The name of the component itself is available during assignments as
attribute 'name' (any pre-existing attribute 'name' is temporarily
masked). After all assignments are complete, the value of 'name' is
enforced at the object level. Thus, `modify` expressions can modify
component names.

As currently implemented, the expression is evaluated by
[`eval_tidy`](https://rlang.r-lib.org/reference/eval_tidy.html), with
attributes supplied as the `data` argument. Thus, names in the
expression may be disambiguated, e.g. with `.data`. See examples.

## See also

Other modify:
[`modify()`](https://bergsmat.github.io/yamlet/reference/modify.md),
[`named()`](https://bergsmat.github.io/yamlet/reference/named.md),
[`selected()`](https://bergsmat.github.io/yamlet/reference/selected.md),
[`selected.default()`](https://bergsmat.github.io/yamlet/reference/selected.default.md)

## Examples
