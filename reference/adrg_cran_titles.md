# Package titles from CRAN, at the versions in the lockfile

Looks up the title of each package at the version recorded in the
lockfile, for the Description/Purpose column of Appendix I.
[`adrg_packages()`](https://phuse-org.github.io/adrgOS/reference/adrg_packages.md)
takes the title from the lockfile when it records one, and otherwise
from the package as installed, which can be a different version. This
reads it from the CRAN metadata service at <https://crandb.r-pkg.org>
instead.

## Usage

``` r
adrg_cran_titles(lockfile, packages = NULL)
```

## Arguments

- lockfile:

  Path to the lockfile, of renv or of uvr.

- packages:

  Names of the packages to look up. `NULL` looks up every package in the
  lockfile; pass the packages of
  [`adrg_packages()`](https://phuse-org.github.io/adrgOS/reference/adrg_packages.md)
  to look up only those the programs use.

## Value

A data frame with the columns `package`, `version` and `title` (`NA`
when not found). Give the titles under `packages:` in `adrg.yml` as
`description:`.

## Details

Only package names and versions are sent. Packages that are not from
CRAN, or whose version CRAN does not know, get no title.

## Examples

``` r
if (FALSE) { # \dontrun{
adrg_cran_titles("renv.lock", c("dplyr", "admiral"))
} # }
```
