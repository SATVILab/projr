# Send one HTTP request to GitHub

A thin wrapper around curl. GET requests follow redirects; libcurl does
not send the `Authorization` header to a different host (such as
GitHub's asset storage) after a redirect.

## Usage

``` r
.gh_request(
  method,
  url,
  headers = character(),
  body_json = NULL,
  body_file = NULL,
  dest_file = NULL,
  max_bytes = NULL
)
```

## Arguments

- method:

  Character string. HTTP method (`"GET"`, `"POST"`, `"DELETE"`, ...).

- url:

  Character string. Request URL, including any query string.

- headers:

  Named character vector of request headers.

- body_json:

  List or `NULL`. Encoded as the JSON request body.

- body_file:

  Character string or `NULL`. Path to a file streamed from disk as the
  raw request body.

- dest_file:

  Character string or `NULL`. Write the response body to this file
  instead of keeping it in memory.

- max_bytes:

  Optional upper bound on bytes written to `dest_file`.

## Value

A list with `status` (integer), `headers` (named list, lower-case names)
and `body_raw` (raw vector; empty when `dest_file` is used).
