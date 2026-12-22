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

  A function of the raw value of the block, a data.frame. It returns a
  ggplot or a patchwork.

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

Use `formats = "png"` for a figure in a Word file. Quarto puts a PDF
into the `.docx` as a PDF, and not as an image format of Word.

For a figure of the data of each person, such as a histogram, the block
returns counts, for example from
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md).

The device of a PDF is
[`grDevices::pdf()`](https://rdrr.io/r/grDevices/pdf.html). It embeds no
font and draws the characters of the encoding Latin-1 only. It draws a
hyphen for the minus sign U+2212, and it gives a warning for each
character that it replaces. Use `formats = "png"` for a figure with
another character too.

## See also

Other blocks:
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md),
[`block()`](https://www.rwhite.no/writeit/reference/block.md),
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
[`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
[`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md),
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md),
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md),
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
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
