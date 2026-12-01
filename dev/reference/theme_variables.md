# The names of the theme variables

Gives the full names of the theme variables, such as
`"--bk-color-primary"`. The theme variables are the CSS variables
through which a frontend, or an app's theme, which
[`new_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/new_blockr_theme.md)
makes, gives the page the look that it likes. The stylesheet of
blockr.ui gives each of them a default, for light mode and for dark
mode.

## Usage

``` r
theme_variables()
```

## Value

A character vector of the names, each under the prefix `--bk-`.

## Details

The names come from the list of theme variables, which the client of
blockr.ui declares, and which its build writes into
`inst/js/theme-variables.json`. The build preset `@blockr/ui/build`
checks every package's build against the same list, so the names in R
and in JS never disagree. A minor release of blockr.ui may add a name,
and only a major release removes or renames one.

## Examples

``` r
theme_variables()
#>  [1] "--bk-color-background"             "--bk-color-foreground"            
#>  [3] "--bk-color-card"                   "--bk-color-card-foreground"       
#>  [5] "--bk-color-popover"                "--bk-color-popover-foreground"    
#>  [7] "--bk-color-primary"                "--bk-color-primary-foreground"    
#>  [9] "--bk-color-primary-text"           "--bk-color-secondary"             
#> [11] "--bk-color-secondary-foreground"   "--bk-color-muted"                 
#> [13] "--bk-color-muted-foreground"       "--bk-color-accent"                
#> [15] "--bk-color-accent-foreground"      "--bk-color-destructive"           
#> [17] "--bk-color-destructive-foreground" "--bk-color-destructive-text"      
#> [19] "--bk-color-warning"                "--bk-color-warning-foreground"    
#> [21] "--bk-color-warning-text"           "--bk-color-success"               
#> [23] "--bk-color-success-foreground"     "--bk-color-success-text"          
#> [25] "--bk-color-border"                 "--bk-color-input"                 
#> [27] "--bk-color-ring"                   "--bk-font-sans"                   
#> [29] "--bk-font-mono"                    "--bk-text-xs"                     
#> [31] "--bk-text-sm"                      "--bk-text-base"                   
#> [33] "--bk-text-lg"                      "--bk-radius"                      
#> [35] "--bk-shadow-sm"                    "--bk-shadow-md"                   
#> [37] "--bk-shadow-lg"                    "--bk-spacing"                     
#> [39] "--bk-z-index-overlay"             
```
