# Undo manual Git and R package ignore rules

Add Git exceptions and remove exact manual R package exclusions. Use the
`_git` or `_rbuild` helpers to change only one file.
`projr_unignore_manual()` treats missing paths as files unless they end
in a slash.

## Usage

``` r
projr_unignore_manual(unignore)

projr_unignore_manual_dir(unignore)

projr_unignore_manual_file(unignore)

projr_unignore_manual_file_git(unignore)

projr_unignore_manual_dir_git(unignore)

projr_unignore_manual_file_rbuild(unignore)

projr_unignore_manual_dir_rbuild(unignore)
```

## Arguments

- unignore:

  Character vector of file or directory paths.

## Value

Invisibly, `TRUE` for a Git update. For helpers that also edit
`.Rbuildignore`, `TRUE` means a manual rule was removed for each path
and no remaining rule matches those paths or their parents. Otherwise
returns `FALSE`, including for empty input.

## Details

Git exceptions start with `!` and follow the managed section. Git may
still ignore files under an excluded parent directory. The Git-only
helpers accept an optional `!` prefix and a `/**` suffix for
directories. A Git exception must name a target after removing these
markers. The combined helpers check every target before editing either
file. They reject leading `!`, backslashes and Git wildcard characters,
and anchor file exceptions to the project root so a basename cannot
expose files in other directories. A valid Git exception can still be
added when no matching R rule can be removed.

R combines all exclusions in `.Rbuildignore`. An exception cannot
override another rule. The R helpers remove exact manual rules written
by
[`projr_ignore_file_rbuild()`](https://satvilab.github.io/projr/reference/projr_ignore.md)
and
[`projr_ignore_dir_rbuild()`](https://satvilab.github.io/projr/reference/projr_ignore.md)
outside the managed section. Supply literal project-relative paths
without wildcards, `./` or `../`. The combined and R helpers refuse
paths with leading or trailing whitespace before editing either file.
The R helpers leave the file unchanged if a selected path lacks a manual
rule or its generated pattern is not fully literal. R matches exclusions
without regard to case. Removing a single rule can include every case
variant of a file or directory name in the source package. Review any
remaining exclusions, including those on parent directories. Change
managed rules through project settings. Check the source tarball from
`R CMD build` to confirm inclusion, since R also applies built-in
exclusions and individual files in a directory can have their own rules.

## See also

[`projr_ignore()`](https://satvilab.github.io/projr/reference/projr_ignore.md),
[`projr_ignore_auto()`](https://satvilab.github.io/projr/reference/projr_ignore_auto.md)

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-unignore")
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

projr_ignore_file("README.md")
projr_unignore_manual("README.md")
projr_unignore_manual_dir("data")
readLines(".gitignore")
#> [1] "README.md"                                                                      
#> [2] ""                                                                               
#> [3] "# Start of projr section: do not edit by hand (update with projr_ignore_auto())"
#> [4] "/_output/**"                                                                    
#> [5] ""                                                                               
#> [6] "# End of projr section"                                                         
#> [7] ""                                                                               
#> [8] "!/README.md"                                                                    
#> [9] "!data/**"                                                                       
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
