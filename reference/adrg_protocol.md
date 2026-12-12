# Protocol number and title (ADRG Section 2.1)

Writes the protocol number, title and versions of Section 2.1. The
protocol number is the protocol name recorded in the define.xml, and the
title is the trial title in the trial summary (TS) dataset, parameter
`TITLE`. The protocol versions are in neither and are supplied through
`protocol`.

## Usage

``` r
adrg_protocol(define = NULL, sdtm = NULL, protocol = list())
```

## Arguments

- define:

  Path to the define.xml of the analysis data.

- sdtm:

  Folder that holds the tabulation datasets (`ts`).

- protocol:

  List of values that are not in the files; see above.

## Value

A character string of class `knit_asis` with the three lines of the
template. A value that is not known is left empty, as in the blank
template. The values are attached as the attribute `values`.

## Details

`protocol` is a list with any of `number`, `title` and `versions`; an
entry replaces what is read from the files.
