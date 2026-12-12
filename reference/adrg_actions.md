# What is left to do in an ADRG, as actions

Turns the completion status of an ADRG
([`adrg_status()`](https://phuse-org.github.io/adrgOS/reference/adrg_status.md))
into the actions that close its open items, so that they can be shared
out and worked through. Each open item becomes one action of one of five
kinds:

## Usage

``` r
adrg_actions(qmd = "adrg.qmd", config = file.path(dirname(qmd), "adrg.yml"))
```

## Arguments

- qmd:

  Path to the ADRG Quarto file.

- config:

  Path to the settings file. The default is `adrg.yml` beside `qmd`.

## Value

A data frame of class `adrg_actions`, one row per open item, with the
columns `kind` (a factor with the five kinds above, in that order),
`section`, `title`, `detail`, `status` (`To do` or `To confirm`),
`setting` (the entry of `adrg.yml` that closes it, or `NA`), `question`
(the `id` of a checked question, or `NA`) and `line` (for `Write`, the
line of the section's heading in `qmd`, or `NA`).

## Details

- `Connect`: point `adrg.yml` at a study file that is not set.

- `Check`: look at what was read from the files, which could not be read
  or is incomplete.

- `Confirm`: accept or change a suggested answer, or resolve a value
  marked "To confirm".

- `Fill in`: give a fact that no file records, under an entry of
  `adrg.yml`.

- `Write`: write the narrative of a section in `adrg.qmd`.

Printing the result gives the actions as a checklist, grouped by kind,
to paste into an email, a ticket or meeting notes.
[`adrg_app()`](https://phuse-org.github.io/adrgOS/reference/adrg_app.md)
shows the same list as its home screen.

## Examples

``` r
study <- file.path(tempdir(), "study")
use_adrg_template(study, overwrite = TRUE)
actions <- adrg_actions(file.path(study, "adrg.qmd"))
table(actions$kind)
#> 
#> Connect   Check Confirm Fill in   Write 
#>      21       0       0       3      18 
head(actions[actions$kind == "Write", c("section", "title")])
#> ADRG: 6 actions open ()
#> 
#> 
```
