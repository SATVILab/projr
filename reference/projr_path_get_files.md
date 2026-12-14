# Look up the paths declared for a file group

A group such as `files.raw` is looked up as `"files-raw"`. The vector
retains literal paths and their optional names, even if the files do not
exist yet. Unnamed wildcards expand in place to current matches in byte
order, once per path. Use `*.csv` for root files and `data/**/*.csv` for
files in `data/` and its subdirectories. See
[`vignette("config-reference")`](https://satvilab.github.io/projr/articles/config-reference.md)
for exclusions and missing-file policies.

## Usage

``` r
projr_path_get_files(label, format = c("auto", "relative", "absolute"))
```

## Arguments

- label:

  File group label, including the `files-` prefix.

- format:

  Use `"absolute"` for full paths. Both `"relative"` and `"auto"` return
  paths relative to the current working directory.

## Value

A character vector of file paths.

## See also

[`projr_path_get_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_dir.md)

## Examples

``` r
dir <- tempfile()
dir.create(dir)
old_wd <- setwd(dir)
writeLines("files: {raw: ['*.csv', {notes: notes.txt}]}", "_projr.yml")
writeLines("value", "survey.csv")
projr_path_get_files("files-raw")
#>                     notes 
#> "survey.csv"  "notes.txt" 
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
