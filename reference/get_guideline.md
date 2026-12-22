# Get a reporting checklist from rwhite.no

`get_guideline()` lists the checklists of
<https://www.rwhite.no/guidelines.html>. `get_guideline("strobe")`
downloads one of them to `guidelines/strobe.yml` in `home`.

## Usage

``` r
get_guideline(name = NULL, home = ".", overwrite = FALSE)
```

## Arguments

- name:

  The ids of one or more checklists, such as `"strobe"`. `NULL` lists
  the checklists and writes no file.

- home:

  The top folder of the project.

- overwrite:

  `TRUE` replaces a file that is there with other bytes.

## Value

Without `name`, invisibly a data.frame with one row for each checklist
and the character columns `id`, `title`, `about` (the kind of study),
`version`, `licence`, `file` and `md5`. With `name`, invisibly the paths
of the files, one for each distinct name.

## Details

Each file is checked as
[`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md)
checks it before it is written, and its md5 must be that of the list of
the site. An unknown name, a failed download, a file that breaks the
schema or another md5 stops the call, and no file is written.

A file that is there already with the same bytes stays. When its bytes
differ, the call stops unless `overwrite` is `TRUE`. A key that the
project added, such as `design` or `not_applicable`, makes the bytes
differ, and `overwrite = TRUE` removes it.

No other function of writeit downloads a file. To use your own
checklist, write it to `guidelines/<id>.yml` with the keys of
[`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md).

## See also

Other guidelines:
[`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md)

## Examples

``` r
if (FALSE) { # \dontrun{
get_guideline()
get_guideline("strobe")
} # }
```
