# Write the blocks file

`write_blocks()` writes a named list of block values and their stamp to
`path` with
[`qs2::qs_save()`](https://rdrr.io/pkg/qs2/man/qs_save.html). It is the
only function of writeit that writes a blocks file.

## Usage

``` r
write_blocks(values, path, stamp)
```

## Arguments

- values:

  A list that is not a data.frame. Each element has a name that is not
  `NA` and not empty, and no name is there twice. An empty list is
  allowed.

- path:

  The path of the blocks file.

- stamp:

  The stamp of
  [`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md).
  Give the stamp that was made with the values. A project whose values
  come from a server has no results file, so the stamp MUST come from
  the server with the values.

## Value

`path`, invisibly.

## Details

The file holds `values` with `stamp` as the attribute `writeit_blocks`.
A stamp that `values` has already is replaced. `write_blocks()` stops on
a stamp that is not valid, and compares it with no file.

## See also

Other blocks:
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md),
[`block()`](https://www.rwhite.no/writeit/reference/block.md),
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
[`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
[`external()`](https://www.rwhite.no/writeit/reference/external.md),
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md),
[`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md),
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md),
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md),
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
[`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md)

## Examples

``` r
stamp <- list(
  schema = 2L,
  results_md5 = "00112233445566778899aabbccddeeff",
  results_file = "results.qs2",
  code_md5 = "ffeeddccbbaa99887766554433221100",
  source_md5 = c(run.R = "fedcba9876543210fedcba9876543210"),
  run_all = FALSE,
  version = "v001",
  scenario = NULL,
  sim = NULL,
  fake = FALSE,
  manifest_extra = list()
)
path <- tempfile(fileext = ".qs2")
write_blocks(list(estimates = data.frame(est = 1.2)), path, stamp)
unlink(path)
```
