# Packages submitted (ADRG Appendix I)

Builds the table for Appendix I of the ADRG: one row per package used by
the submitted programs, with its version, purpose, direct dependencies
and whether it is open-source or proprietary.

## Usage

``` r
adrg_packages(
  programs_dir = NULL,
  lockfile = NULL,
  pattern = "\\.[rR]$",
  overrides = list()
)
```

## Arguments

- programs_dir:

  Folder that holds the programs. `NULL` gives an empty table.

- lockfile:

  Path to the lockfile, of renv (JSON) or of uvr (`uvr.lock`).

- pattern:

  Regular expression that identifies the submitted programs by file
  name.

- overrides:

  Named list of per-package details; see above.

## Value

A data frame with the columns of the template table:
`Macro/Function/Package Name`, `Version (if applicable)`,
`Description/Purpose`, `Dependencies` and `Proprietary/Open-Source`.

## Details

The packages are those the programs attach or call (see
[`adrg_program_packages()`](https://phuse-org.github.io/adrgOS/reference/adrg_program_packages.md)).
Versions and dependencies are read from the renv lockfile. A package is
classified as Open-Source when the lockfile records it as coming from
CRAN or Bioconductor; packages from other sources (such as GitHub, local
installs, or custom repositories) are marked `"To confirm"` so the
author can verify them under `overrides`.

`overrides` supplies what the lockfile cannot: the description of each
package, and the details of packages that are not in the lockfile. It is
a named list with one entry per package, each a list with any of
`version`, `description`, `dependencies` and `classification`.

The lockfile records the packages a package needs to be installed. This
includes packages it links to at compile time (such as `cpp11`) as well
as its Imports and Depends, so these appear in the Dependencies column.

The description of a package is its title: taken from the lockfile when
it records one, and otherwise from the package as installed. Give
`description` in `overrides` to replace it.
