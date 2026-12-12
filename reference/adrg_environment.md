# Software and configuration (ADRG Section 7)

Builds the software table at the start of Section 7 of the ADRG. The R
version and the package management tool are read from the renv lockfile.
The operating system and any other software, such as the IDE, are not
recorded in a lockfile and are supplied through `environment`.

## Usage

``` r
adrg_environment(lockfile = NULL, environment = list())
```

## Arguments

- lockfile:

  Path to the renv lockfile. `NULL` when there is none.

- environment:

  List of details that are not in the lockfile; see above.

## Value

A data frame with one row per field of the template table and the
columns `Field` and `Value`. With no lockfile and no `environment`,
every value is empty, as in the blank template.

## Details

`environment` is a list with any of:

- `os`: the operating system and platform used for the analysis.

- `software`: other software to list after the R version, for example
  the IDE and RTools versions.

- `management_tool`: text to use in place of the one derived from the
  lockfile, or the tool used when there is no lockfile.

The initial date is always 01 January 1970, the origin of dates in R.
