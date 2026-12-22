# Read the record of a rendered draft

`read_rendered()` reads `resources/rendered.tsv`, which
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
writes into the folder of a draft. It tells which blocks file the draft
shows.

## Usage

``` r
read_rendered(built)
```

## Arguments

- built:

  The folder of the draft, for example `"manuscript/built/v001_m01"`.

## Value

`NULL` for a draft without a record. Otherwise a list with these 5
elements:

- `numbers`: the digest of the block values, of the value code and of
  `source_md5`, 32 lower-case hex digits. A new run of the analysis with
  the same values and the same code does not change it.

- `code`: the digest of the code of the blocks and of the formatters, 32
  lower-case hex digits.

- `values`: the argument `blocks_values` of
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md),
  the path of the blocks file relative to the project folder. It ends
  with `.qs2`. An absolute path is `NA`.

- `fake`: `"TRUE"` when the values of that file are fake, and `"FALSE"`
  otherwise.

- `files`: the md5 of each file of the draft, 32 lower-case hex digits,
  named by the file.

## Details

`read_rendered()` checks the form of each field, and compares the record
with no file. The rule `draft_current` of
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
does. A field that is absent, cut off, empty or of another form is `NA`.
The rules `draft_current` and `real_values_used` fail a draft with such
a field.

## See also

Other drafts:
[`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md),
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md),
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)

## Examples

``` r
built <- tempfile()
dir.create(file.path(built, "resources"), recursive = TRUE)
writeLines(
  c("name\tmd5", "values\tresults/v001/real/blocks.qs2", "fake\tFALSE"),
  file.path(built, "resources", "rendered.tsv")
)
read_rendered(built)$values
#> [1] "results/v001/real/blocks.qs2"
unlink(built, recursive = TRUE)
```
