# Update `.gitignore` and `.Rbuildignore` with projr-managed ignores

Refresh the managed section of each ignore file from the project
settings. Keep user rules outside that section and skip unchanged files.

## Usage

``` r
projr_ignore_auto()
```

## Value

Called primarily for its side effects (modifying `.gitignore` and/or
`.Rbuildignore`). Returns `TRUE` invisibly.

## Details

By default, projr keeps undeclared root files with data and output
suffixes such as `.csv`, `.pdf` and `.knit.md` out of Git. A build
reports newly ignored files and lists them in the detailed log. Use
`ignore-git: false` on a file group to keep its files visible, or set
`settings.git.ignore-undeclared: false` to disable these Git rules.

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
