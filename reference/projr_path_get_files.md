# Look up the paths declared for a file group

A group such as `files.raw` is looked up as `"files-raw"`. The vector
retains declaration order and optional names, even for paths that do not
exist yet. Named and unnamed entries can be mixed.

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
