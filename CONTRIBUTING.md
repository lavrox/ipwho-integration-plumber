# Contributing to ipwhoPlumber

Notes for maintainers. To use the package, see the [README](README.md).

## Development

```bash
Rscript -e 'install.packages(c("curl", "jsonlite", "plumber", "promises", "testthat", "callr", "httpuv", "later"))'
R CMD build .
R CMD check --no-manual ipwhoPlumber_*.tar.gz   # installs it and runs the tests
```

CI (`.github/workflows/ci.yml`) does the same on every pull request, with R 4.3 and the current release (name the versions in the README if that changes), then installs the built package and runs the example. It has no API key and makes no calls to api.ipwho.org.

The tests use a real plumber router with a stand-in for the API; `tests/testthat/test-server.R` also runs a plumber server and a stand-in API in separate R processes. `tests/testthat/reply-91.0.0.1.json` is a reply captured from the live API.

## Publishing to CRAN

From a fresh clone of `main`: `R CMD build .`, check the tarball with `R CMD check --as-cran`, then submit it at https://cran.r-project.org/submit.html. CRAN emails the maintainer address in `DESCRIPTION` to confirm, so that mailbox must be read. Before the first release, delete the "Until the first release" line from the README.

The version is in `DESCRIPTION` and, for the `User-Agent` header, in `R/client.R`; a test fails if they differ.

## Layout

`R/filters.R` (the filters and rules) · `R/client.R` (lookup and cache) · `R/address.R` (IP addresses) · `man/` (help pages, written by hand) · `tests/testthat/` · `inst/example/app.R`.
