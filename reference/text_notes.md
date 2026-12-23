# List the notes for the read of a manuscript text

`text_notes()` gives each unfinished marker, each word that often marks
mannered prose and each corrective contrast of the `.md` files `files`.
A note is a candidate for a human read: it is not a rule finding.

## Usage

``` r
text_notes(files)
```

## Arguments

- files:

  The paths of the `.md` files.

## Value

A data.frame with one row for each note. Its columns are `file`, the
path as `files` gives it, `line`, `kind` and `match`, the first match on
the line. `match` is `NA` for an unfinished marker. The rows come by
file, then by kind in the order above, then by line.

## Details

`text_notes()` reads each file as the rules `no_em_dash`,
`no_list_lines` and `no_internal_names` of
[`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
read it. An image, also one whose caption goes over lines, an HTML
comment and a display math block become blank lines, and each HTML tag
and inline math span is removed. A Word comment and a tracked deletion
are no text. A line keeps its number. The kinds of note are:

- `"unfinished marker"`: the line holds `TODO`, `[VERIFY` or `NOTE: `.

- `"mannered prose"`: the line holds a word such as "notably", "robust"
  or "highlight", in any case.

- `"corrective contrast"`: the line holds ", not", "not only", "not X
  but", "rather than" or "instead of", in any case.

## See also

[`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
for the text rules that read the same files.

## Examples

``` r
f <- tempfile(fileext = ".md")
writeLines(
  c("Notably, the risk rose. TODO", "We used counts rather than rates."),
  f
)
text_notes(f)
#>                                  file line                kind       match
#> 1 /tmp/RtmpJt0ANX/file19c6105518e9.md    1   unfinished marker        <NA>
#> 2 /tmp/RtmpJt0ANX/file19c6105518e9.md    1      mannered prose     Notably
#> 3 /tmp/RtmpJt0ANX/file19c6105518e9.md    2 corrective contrast rather than
unlink(f)
```
