# Update `.gitignore` and `.Rbuildignore` with projr-managed ignores

The `projr_ignore_auto()` function updates the project’s `.gitignore`
and `.Rbuildignore` files to reflect directories and files managed by
projr, as well as other directories and files that should clearly be
ignored. They are kept up-to-date with the project's configuration, and
are written within a demarcated section of the file.

## Usage

``` r
projr_ignore_auto()
```

## Value

Called primarily for its side effects (modifying `.gitignore` and/or
`.Rbuildignore`). Returns `TRUE` invisibly.

## See also

[`projr_ignore_file()`](https://satvilab.github.io/projr/reference/projr_ignore.md),
[`projr_ignore_dir()`](https://satvilab.github.io/projr/reference/projr_ignore.md)

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-ignore-auto")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:",
    "  output:",
    "    path: _output"
  ),
  "_projr.yml"
)

projr_ignore_auto()
readLines(".gitignore")
#>  [1] "# Start of projr section: do not edit by hand (update with projr_ignore_auto())"
#>  [2] "/_output/**"                                                                    
#>  [3] ""                                                                               
#>  [4] "/.projr/manifests/.versions.lock"                                               
#>  [5] "/.projr/build.lock"                                                             
#>  [6] "/.projr/publication-recovery/"                                                  
#>  [7] "/.projr/recovery/"                                                              
#>  [8] "/.projr/pending-publications/"                                                  
#>  [9] "/.projr/logs/**"                                                                
#> [10] "/.projr/source/**"                                                              
#> [11] "/.projr/stages/"                                                                
#> [12] "/.projr/staging/"                                                               
#> [13] "/.projr/dev/"                                                                   
#> [14] "/.projr/v*/"                                                                    
#> [15] "/.projr/build.unlock.lock"                                                      
#> [16] ".Renviron"                                                                      
#> [17] ".env"                                                                           
#> [18] ".env.local"                                                                     
#> [19] ".httr-oauth"                                                                    
#> [20] "_environment.local"                                                             
#> [21] ".projr-source-*/"                                                               
#> [22] "# End of projr section"                                                         
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
