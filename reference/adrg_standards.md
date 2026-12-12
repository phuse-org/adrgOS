# Study data standards and dictionaries (ADRG Section 1.3)

Builds the Study Data Standards and Dictionary Inventory table of the
ADRG from the define.xml files of the analysis and tabulation data.

## Usage

``` r
adrg_standards(define = NULL, sdtm_define = NULL, standards = list())
```

## Arguments

- define:

  Path to the define.xml of the analysis (ADaM) data.

- sdtm_define:

  Path to the define.xml of the tabulation (SDTM) data.

- standards:

  List of values that are not in the define.xml files; see above.

## Value

A data frame with the columns `Standard or Dictionary` and
`Versions Used`, with the rows of the template table. With no inputs the
values are empty, as in the blank template.

## Details

One define.xml that describes both the tabulation and the analysis
datasets can be given as `define` alone.

The standard and its version, the Define-XML version and the
dictionaries (MedDRA, WHODrug) are read from the define.xml files.
Controlled terminology versions are read when the define.xml lists them,
which Define-XML 2.1 does and 2.0 does not.

`standards` fills or replaces any row. It is a list with any of `sdtm`,
`sdtm_ct`, `adam`, `adam_ct`, `define`, `taug`, `medications`,
`medical_events` and `other`. For the medical events dictionary, give
`"Initial: ...\n\nFinal: ..."` to show the two versions on separate
lines.
