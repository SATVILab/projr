# Manually Ignore Files or Directories in `.gitignore` and `.Rbuildignore`

These functions allow manual addition of files and directories to the
`.gitignore` and `.Rbuildignore` files, outside of the automatic
management provided by the `projr` package.

- `projr_ignore`: General function to add both files and directories to
  both `.gitignore` and `.Rbuildignore`. If a path does not exist, it is
  treated as a file.

- `projr_ignore_dir`: Specifically adds directories to both `.gitignore`
  and `.Rbuildignore`.

- `projr_ignore_file`: Specifically adds files to both `.gitignore` and
  `.Rbuildignore`.

- `projr_ignore_dir_git` and `projr_ignore_file_git`: Add directories or
  files explicitly to `.gitignore`.

- `projr_ignore_dir_rbuild` and `projr_ignore_file_rbuild`: Add
  directories or files explicitly to `.Rbuildignore`.

## Usage

``` r
projr_ignore(ignore, force_create = TRUE)

projr_ignore_dir(ignore, force_create = TRUE)

projr_ignore_file(ignore)

projr_ignore_file_git(ignore, force_create = TRUE)

projr_ignore_dir_git(ignore, force_create = TRUE)

projr_ignore_file_rbuild(ignore, force_create = TRUE)

projr_ignore_dir_rbuild(ignore, force_create = TRUE)
```

## Arguments

- ignore:

  A character vector of file or directory paths to be ignored. Paths
  must be valid non-empty strings.

- force_create:

  logical. If `FALSE`, then the function will only add to the
  corresponding ignore file (`.gitignore`/`.Rbuildignore`) if it already
  exists, OR if it is warranted (i.e. if there is a Git repository or
  DESCRIPTION file, respectively). If `TRUE`, then the function will
  create the ignore file if it does not exist, even if there is no Git
  repository or DESCRIPTION file, and will add the specified paths to
  it. Default is `TRUE`.

## Value

Invisibly returns `TRUE` if the operation succeeds, or `FALSE` if the
input contains invalid (empty) paths.

## Details

These functions provide fine-grained control for cases where users want
to manually ignore specific paths permanently. They do not interact with
the automated ignore management system of `projr`.

- Non-existent paths provided to `projr_ignore` are assumed to be files.

- For `.gitignore`, directories are automatically appended with `/**` if
  missing, ensuring proper Git ignore syntax.

- For `.Rbuildignore`, paths are converted to regular expressions using
  `glob2rx` for compatibility with R's build tools.

## See also

`projr_ignore_auto` for dynamically managed ignore entries, and
`projr_unignore_manual` for adding Git exceptions and removing exact
manual R package rules.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-ignore")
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

projr_ignore(c("scratch.log", "scratch/"))
projr_ignore_file("notes.txt")
projr_ignore_dir("tmp")
readLines(".gitignore")
#> [1] "tmp/**"                                                                         
#> [2] "notes.txt"                                                                      
#> [3] "scratch//**"                                                                    
#> [4] "scratch.log"                                                                    
#> [5] ""                                                                               
#> [6] "# Start of projr section: do not edit by hand (update with projr_ignore_auto())"
#> [7] "/_output/**"                                                                    
#> [8] ""                                                                               
#> [9] "# End of projr section"                                                         
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
