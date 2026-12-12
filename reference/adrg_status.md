# Completion status of an ADRG

Reads an ADRG written from the Quarto template and reports, section by
section, what is generated, what is waiting for confirmation and what is
still to do. Use it as the to-do list for a study's ADRG.

## Usage

``` r
adrg_status(qmd = "adrg.qmd", config = file.path(dirname(qmd), "adrg.yml"))
```

## Arguments

- qmd:

  Path to the ADRG Quarto file.

- config:

  Path to the settings file. The default is `adrg.yml` beside `qmd`.

## Value

A data frame of class `adrg_status` with the columns `Section`, `Item`,
`Type`, `Status` (`Done`, `To confirm` or `To do`) and `Detail`.

## Details

Each row is one item of a section, of one of three types:

- `Generated`: a table built by adrgOS from the study's files and
  `adrg.yml`. It is `To do` while its paths are not set or cells that
  the author must supply are empty.

- `Suggested answer`: a yes/no question checked by
  [`adrg_checks()`](https://phuse-org.github.io/adrgOS/reference/adrg_checks.md).
  It is `To confirm` until the answer is given under `answers:` in
  `adrg.yml`.

- `Hand-written`: the text of the section. It is `To do` while prompts
  of the blank template remain (text such as `(insert your text here)`
  or `<Yes/No>`, empty table rows, labels with nothing after them).

Any item that contains the words "To confirm" is reported as
`To confirm`, so authors can mark open points in the text or in
`adrg.yml` and find them again here.

The status shows what remains to be filled in. It does not judge whether
what has been written is correct or sufficient.
