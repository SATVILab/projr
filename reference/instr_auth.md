# Two-minutes or less authorisation instructions

Print easy-to-follow, step-by-step instructions for authorisation to
GitHub.

## Usage

``` r
projr_instr_auth_github()
```

## Value

Invisibly returns `NULL`, called for its side effect of printing
authentication instructions.

## Examples

``` r
projr_instr_auth_github()
#> ℹ GitHub authentication is required to create or use a GitHub  repository.    You can set this up in under two minutes:  1. If you do not have a GitHub account, create one at  https://github.com  2. Create a personal access token at  https://github.com/settings/tokens  3. In R, run gitcreds::gitcreds_set()  4. Paste the token you copied from your browser into the R     console and press Enter    After this, projr will automatically detect your GitHub  credentials when needed.    For more details, see https://happygitwithr.com/https-pat#tldr 
```
