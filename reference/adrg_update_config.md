# Update entries of the study settings file

Writes entries of `adrg.yml` and leaves the rest of the file as it is,
including the comments that describe each entry. An entry given here
replaces the entry of the same name; entries not given are not touched.

## Usage

``` r
adrg_update_config(values, path = "adrg.yml")
```

## Arguments

- values:

  Named list of entries, as
  [`adrg_config()`](https://phuse-org.github.io/adrgOS/reference/adrg_config.md)
  would read them. `NULL` or an empty value leaves the entry empty.

- path:

  Path to the settings file. It is created if it does not exist.

## Value

`path`, invisibly.

## Details

Where an entry is a list of single values whose lines are each on one
line, such as `paths:` in the template, each value is replaced in place,
so the comment after it is kept. Other entries are written out again in
full.

## Examples

``` r
path <- tempfile(fileext = ".yml")
adrg_update_config(list(paths = list(define = "define.xml"), draft = TRUE), path)
readLines(path)
#> [1] "paths:"               "  define: define.xml" ""                    
#> [4] "draft: true"         
```
