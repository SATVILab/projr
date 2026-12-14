# Create a local `projr` profile

Create a Git-ignored `_projr-local.yml` with commented examples for
directory and cache paths, R and Python executables and profile
selection. Creation stops if the file exists, Git tracks the path, or an
ignore exception would expose the local file.

## Usage

``` r
projr_profile_create_local()
```

## Value

Invisibly returns `TRUE` if `_projr-local.yml` was created.

## Details

The template leaves the active settings unchanged. Remove the leading
`# ` from the setting you want and its parent keys, keeping the
indentation. Edit the value for this machine. Local settings override
named profiles and the base configuration. See
[`vignette("config-reference", package = "projr")`](https://satvilab.github.io/projr/articles/config-reference.md)
for all settings.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-profile-local")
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

before <- projr_yml_get()
projr_profile_create_local()
readLines("_projr-local.yml")
#>  [1] "# Uncomment a setting and its parent keys, keeping the indentation."         
#>  [2] "# Edit the value for this machine. Commented settings inherit shared values."
#>  [3] "# directories:"                                                              
#>  [4] "#   output:"                                                                 
#>  [5] "#     path: _output"                                                         
#>  [6] "#   cache:"                                                                  
#>  [7] "#     path: _tmp"                                                            
#>  [8] "# settings:"                                                                 
#>  [9] "#   r:"                                                                      
#> [10] "#     path: /path/to/Rscript"                                                
#> [11] "#   python:"                                                                 
#> [12] "#     path: /path/to/python"                                                 
#> [13] "# profile: cluster"                                                          
identical(before, projr_yml_get())
#> [1] TRUE
projr_profile_delete_local()
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
