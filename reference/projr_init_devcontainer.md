# Initialize an R devcontainer

Select an exact R version. The default searches the image catalogue for
a plain-R SATVILab image first, then Rocker. Existing configurations are
preserved unless `overwrite = TRUE`.

## Usage

``` r
projr_init_devcontainer(
  r_version = NULL,
  image = NULL,
  provider = c("auto", "satvilab", "rocker", "bioconductor"),
  extensions = c("REditorSupport.r", "quarto.quarto", "redhat.vscode-yaml",
    "Posit.air-vscode", "GitHub.vscode-github-actions", "ms-python.python",
    "ms-toolsai.jupyter"),
  overwrite = FALSE,
  project = NULL
)
```

## Arguments

- r_version:

  Exact R version (defaults to the running R), or `"lockfile"` to read
  `renv.lock`.

- image:

  Explicit container image. Overrides catalogue selection.

- provider:

  Image catalogue preference. `"auto"` selects plain R.

- extensions:

  VS Code extension IDs. The defaults include R, Quarto, YAML, Air,
  GitHub Actions, Python, and Jupyter. An empty vector omits extensions.

- overwrite:

  Replace an existing devcontainer configuration.

- project:

  Checkout root. Defaults to the enclosing projr root or the working
  directory.

## Value

Invisibly, the configuration path.

## Examples

``` r
if (FALSE) { # \dontrun{
# Looks up the container image over the network
projr_init_devcontainer(r_version = "lockfile")
} # }
```
