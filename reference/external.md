# Declare a figure or a table that a person made

`external()` declares a figure or a table that no code draws, such as a
flow chart from a drawing program. Give it as the argument `figure` or
`table` of
[`block()`](https://www.rwhite.no/writeit/reference/block.md).

## Usage

``` r
external(name, note, file = NULL)
```

## Arguments

- name:

  The name of the item. A figure has the name `fig_N_<name>`,
  `fig_sN_<name>` or `fig_edN_<name>`, and a table has `tab` in place of
  `fig`. It holds lower-case letters, digits and `_` only, such as
  `fig_1_flow`.

- note:

  One string that tells what the item is and who made it.

- file:

  `NULL`, or the path of the image, relative to the folder of the
  project. It MUST start with `manuscript/`, such as
  `"manuscript/images/flow.png"`, and MUST NOT hold `..` or a backslash.
  The extension MUST be `png`, `jpg`, `jpeg`, `tif`, `tiff`, `svg`,
  `emf` or `pdf`.

## Value

An object of the class `writeit_external`: a list with `name`, `note`
and `file`.

## Details

[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
writes `<name>_external.txt` with `note` into the output folder. With
`file`, it also copies the image there as `<name>.<extension>`, with the
extension in lower case. The two files get no prefix `fake_data_`,
because they hold no value of a block. The image needs no sheet in
`data_behind_figures.xlsx`.

An external item is old when its name, `note` or `file` changed, or when
the image has other bytes. Then run
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
again.

A block MAY have an `external()` and no `fn`. It then has no value, and
it MUST have no `format`, no `digits`, no
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md) and no
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md).
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
leaves it out, and each reader accepts a blocks file without it. So a
new block of this kind needs no new values.

## See also

Other blocks:
[`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md),
[`block()`](https://www.rwhite.no/writeit/reference/block.md),
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md),
[`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md),
[`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md),
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
[`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md),
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md),
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
[`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md),
[`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)

## Examples

``` r
block(figure = external("fig_1_flow", "The flow chart, drawn by hand."))$figure$name
#> [1] "fig_1_flow"
```
