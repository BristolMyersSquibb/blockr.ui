# A theme of an app or of a frontend

A theme gives the page values for some of the theme variables in each
mode, and the files of the fonts that it brings. The function
`new_blockr_theme()` makes a theme in R. An app passes its theme to the
`serve()` of blockr.core. A frontend gives its theme through the
`frontend_theme()` of blockr.core. Core writes the frontend's theme into
the page's head, and then the app's theme. So the app's values win over
the frontend's, and the values of both win over the defaults of
blockr.ui.

## Usage

``` r
new_blockr_theme(light = list(), dark = list(), fonts = list())

is_blockr_theme(x)

# S3 method for class 'blockr_theme'
format(x, ...)
```

## Arguments

- light, dark:

  The values of light mode and of dark mode. Each is a list of strings,
  each under the full name of a theme variable, such as
  `"--bk-color-primary"`. A value is any CSS value.

- fonts:

  The faces of the theme's fonts, a list with a face for each file of a
  font. A face is a list with the font's family, `family`, the path of
  the font's file, `file`, and the `weight` and the `style` of the face.
  The weight and the style default to `"normal"`, as they do for a face
  in CSS.

- x:

  For `is_blockr_theme()`, any object, and for
  [`format()`](https://rdrr.io/r/base/format.html), a theme.

- ...:

  Ignored.

## Value

The function `new_blockr_theme()` returns an object of class
`blockr_theme`, and `is_blockr_theme()` a scalar logical. The method of
[`format()`](https://rdrr.io/r/base/format.html) returns a string, which
is empty for a theme with no values.

## Details

Each value of `light` holds in light mode alone, and each value of
`dark` in dark mode alone. So an app's theme with values for light mode
alone leaves dark mode to the frontend. A value that holds in both
modes, such as a face, goes into both lists.

The function refuses a name that
[`theme_variables()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/theme_variables.md)
lacks, naming it. So a misspelt name, or one that a later blockr.ui
drops, stops the app as it starts. R writes each value into the page as
it is. So the function refuses a value that holds `}` or `<`, which
would end the rule or the element that holds it. It checks a value no
further.

The method of [`format()`](https://rdrr.io/r/base/format.html) returns
the text of the theme's rules, one for each mode that the theme gives
values. Each rule names `:root` twice beside the mode, as in
`:root:root[data-bk-mode="light"]`. So the theme's values win over a
stylesheet that sets a theme variable under
`:root[data-bk-mode="light"]` or `:root[data-bk-mode="dark"]`, whichever
loads first. Core writes the rules of the frontend's theme and of the
app's theme with this method, so the app's rules win by coming later.
The faces of the theme's fonts are core's to write, since core serves
their files.

## Examples

``` r
theme <- new_blockr_theme(
  light = list(
    "--bk-color-primary" = "#be2bbb",
    "--bk-font-sans" = "Inter, sans-serif"
  ),
  dark = list(
    "--bk-color-primary" = "#d66bd3",
    "--bk-font-sans" = "Inter, sans-serif"
  )
)

is_blockr_theme(theme)
#> [1] TRUE

cat(format(theme))
#> :root:root[data-bk-mode="light"] {
#>   --bk-color-primary: #be2bbb;
#>   --bk-font-sans: Inter, sans-serif;
#> }
#> 
#> :root:root[data-bk-mode="dark"] {
#>   --bk-color-primary: #d66bd3;
#>   --bk-font-sans: Inter, sans-serif;
#> }

# A face for a file of Open Sans that blockr.ui ships
new_blockr_theme(
  fonts = list(
    list(
      family = "Open Sans",
      file = system.file(
        "js", "open-sans-latin-italic.woff2",
        package = "blockr.ui"
      ),
      weight = "300 800",
      style = "italic"
    )
  )
)
#> $light
#> list()
#> 
#> $dark
#> list()
#> 
#> $fonts
#> $fonts[[1]]
#> $fonts[[1]]$family
#> [1] "Open Sans"
#> 
#> $fonts[[1]]$file
#> [1] "/home/runner/work/_temp/Library/blockr.ui/js/open-sans-latin-italic.woff2"
#> 
#> $fonts[[1]]$weight
#> [1] "300 800"
#> 
#> $fonts[[1]]$style
#> [1] "italic"
#> 
#> 
#> 
#> attr(,"class")
#> [1] "blockr_theme"
```
