# Start an ADRG for a study from the template

Copies the Quarto ADRG template into a study folder: the template
document (`adrg.qmd`), the study settings file (`adrg.yml`) and the Word
style reference (`reference.docx`). Edit `adrg.yml` to point at the
study's programs and lockfile, write the narrative in `adrg.qmd`, and
render with `quarto render adrg.qmd`.

## Usage

``` r
use_adrg_template(path = ".", version = "v2", overwrite = FALSE)
```

## Arguments

- path:

  Folder to copy the template into. It is created if needed.

- version:

  Template version.

- overwrite:

  Whether to replace files that already exist.

## Value

The paths of the copied files, invisibly.
