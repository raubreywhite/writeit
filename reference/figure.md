# Declare the figure of a block

`figure()` declares a figure that
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
draws from the raw value of one
[`block()`](https://www.rwhite.no/writeit/reference/block.md). Give it
as the argument `figure` of
[`block()`](https://www.rwhite.no/writeit/reference/block.md).

## Usage

``` r
figure(name, fn, width = 7, height = 5, formats = "pdf")
```

## Arguments

- name:

  The name of the figure: `fig_N_<name>`, `fig_sN_<name>` or
  `fig_edN_<name>`, such as `fig_2_timing` or `fig_s1_flow`. It holds
  lower-case letters, digits and `_` only, and at most 31 characters.
  The file of the figure is `<name>.pdf`, and its sheet of
  `data_behind_figures.xlsx` is `<name>`.

- fn:

  A function of the raw value of the block, a data.frame or a named list
  of data.frames. It returns a ggplot, a patchwork, or a grob of grid
  such as a gtable.

- width, height:

  The size of the figure in inches.

- formats:

  The files of the figure: `"pdf"`, `"png"` or both. A PNG has 300 dots
  per inch.

## Value

An object of the class `writeit_figure`: a list with `name`, `fn`,
`width`, `height` and `formats`.

## Details

`fn` MUST draw from its argument only, not from the results or from a
file. It MUST name the package of each function that it calls, for
example
[`ggplot2::ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html).
In `blocks.R`, `fn` is `function(...)` or the name of a function that
starts with `draw_`, see
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md).
It MAY call the functions and the constants of `formatters.R` and of the
analysis files, see
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md).

For a figure of more than one table, the block returns a named list of
data.frames. Each one is a sheet `<name>.<element>`.
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
and
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
stop when a sheet name has more than 31 characters or is there twice.
Excel reads capital and small letters as equal.

Use `formats = "png"` for a figure in a Word file. Quarto puts a PDF
into the `.docx` as a PDF, and not as an image format of Word.

For a figure of the data of each person, such as a histogram, the block
returns counts, for example from
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md).

The device of a PDF is
[`grDevices::cairo_pdf()`](https://rdrr.io/r/grDevices/cairo.html). It
embeds the fonts, and it draws characters outside Latin-1, such as the
minus sign U+2212. On a computer whose R has no cairo,
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
stops on a figure with a PDF, and uses no other device.
`capabilities("cairo")` tells whether R was built with cairo. On macOS,
cairo can also need XQuartz.

## See also

Other blocks:
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md),
[`block()`](https://www.rwhite.no/writeit/reference/block.md),
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
[`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
[`external()`](https://www.rwhite.no/writeit/reference/external.md),
[`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md),
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md),
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md),
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
[`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md),
[`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)

## Examples

``` r
block(
  function(results) return(results$estimates),
  figure = figure("fig_1_estimates", function(x) {
    return(
      ggplot2::ggplot(x, ggplot2::aes(x = term, y = est)) +
        ggplot2::geom_point()
    )
  })
)$figure$name
#> [1] "fig_1_estimates"
```
