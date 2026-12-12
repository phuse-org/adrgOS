# Look up a study on ClinicalTrials.gov

Reads the registration of a study from the ClinicalTrials.gov API
(version 2), for the details of Sections 2.1 and 2.2 of the ADRG that
the study's files may not record. Only the registry identifier is sent.

## Usage

``` r
adrg_trial(id)
```

## Arguments

- id:

  The NCT number of the study, such as `"NCT04368728"`.

## Value

A list with `nct_id`, `number` (the sponsor's study identifier), `title`
(the official title), `brief_title`, `sponsor`, `phase`, `study_type`
and `status`. A value that is not registered is `""`. `number` and
`title` can be given under `protocol:` in `adrg.yml`.

## Details

The protocol number is the sponsor's study identifier, which is usually
the protocol number used in the submission. Check it against the
define.xml before using it.

## Examples

``` r
if (FALSE) { # \dontrun{
adrg_trial("NCT04368728")
} # }
```
