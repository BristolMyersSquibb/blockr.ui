# The theme variables that a theme sets no value for

Gives, for light mode and for dark mode, the theme variables that a
theme sets no value for. For a frontend's theme, which the
`frontend_theme()` of blockr.core returns, those are the defaults of
blockr.ui that the frontend keeps. A frontend's tests compare them with
the defaults that it keeps on purpose. A minor release of blockr.ui may
add a theme variable. The tests of a frontend that does not set it then
fail, and name the new variable. So a frontend keeps a default only by
choice.

## Usage

``` r
unset_variables(theme)
```

## Arguments

- theme:

  A theme, as
  [`new_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/new_blockr_theme.md)
  makes it.

## Value

A list with the components `light` and `dark`, each a character vector
of names of theme variables, in the order of
[`theme_variables()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/theme_variables.md).

## Examples

``` r
theme <- new_blockr_theme(
  light = list("--bk-color-primary" = "#be2bbb"),
  dark = list("--bk-color-primary" = "#d66bd3", "--bk-radius" = "0")
)

unset <- unset_variables(theme)

# The theme variables that the theme sets
setdiff(theme_variables(), unset$light)
#> [1] "--bk-color-primary"
setdiff(theme_variables(), unset$dark)
#> [1] "--bk-color-primary" "--bk-radius"       

# A theme with no values leaves every theme variable unset
identical(
  unset_variables(new_blockr_theme()),
  list(light = theme_variables(), dark = theme_variables())
)
#> [1] TRUE
```
