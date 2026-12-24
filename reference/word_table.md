# Write a table for a manuscript

`word_table()` writes a finished Word table when Quarto or R Markdown
renders a `.docx`. For each other format, and at the console, it writes
a Markdown table of the same cells.

## Usage

``` r
word_table(
  x,
  caption = NULL,
  note = NULL,
  group = NULL,
  spanners = NULL,
  bold = NULL,
  landscape = FALSE,
  path,
  blocks_file,
  formatters_file = NULL,
  results_file = NULL,
  blocks_only = FALSE
)
```

## Arguments

- x:

  A data.frame with text in each column, or the name of the
  [`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md)
  of a block, such as `"tab_1_weekly"`.

- caption:

  `NULL`, or one string: the caption above the table, such as
  `"**Table 1.** Weekly rates."`.

- note:

  `NULL`, or a character vector: the paragraphs below the table.

- group:

  `NULL`, or one or two names of columns of `x`: the group of each row.
  The first name is the upper level.

- spanners:

  `NULL`, or a named list, such as `list("6 weeks" = c("Mean", "P"))`.
  Each name is a header cell over the columns that its element gives. An
  element holds names of columns or numbers of columns of `x`.

- bold:

  `NULL`, or the numbers of the rows of `x` that are bold.

- landscape:

  `TRUE` puts the caption, the table and the note on a landscape page in
  Word.

- path, blocks_file, formatters_file, results_file, blocks_only:

  As in [`txt()`](https://www.rwhite.no/writeit/reference/txt.md). Give
  `path` and `blocks_file` when `x` is a name, and only then.

## Value

An object of the class `knitr_kable`, a character vector of lines. knitr
writes the lines into the document, and the console shows them.

## Details

**The cells.** Format each number first: `word_table()` stops on a
column that is neither character nor factor. `NA` is an empty cell. With
a name, the block gives the raw value and its formatter gives the
data.frame. `word_table()` then stops where
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md) stops, for
example when the results changed after
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md).

**Text in the cells and in the header.** These signs are markup, and
nothing else is:

- `**bold**`, `*italic*`, `^superscript^` and `~subscript~`. A
  superscript and a subscript hold no space.

- `[text]{.mark}`: a yellow highlight, such as for the placeholder
  `[XX%]{.mark}`.

- `<br>`: a new line.

- A backslash before `*`, `^`, `~`, `<br>` or the `[` of a highlight:
  the sign itself.

Stars have their partner as in CommonMark, and within one cell or name.
A sign without a partner, such as the `*` of `14.2*`, is text. The
caption and the note go through Pandoc, so they hold each inline markup
of Pandoc. A backslash at the end of a line of the caption gives a new
line.

**Groups.** Each new value of `group` gives a row over the full width,
and the column leaves the table. The rows of a group MUST be next to
each other. A row whose group is `NA` or `""` stands outside the groups,
such as a total. With two levels, a row with an empty lower group stands
directly in its upper group.

**Columns with one name.** Two columns can have the same name under
different spanners. Give the numbers of such columns in `spanners`, such
as `list("6 weeks" = 2:3, "6 months" = 4:5)`. The columns of a spanner
MUST be next to each other.

**Widths in Word.** The table fills the text width of the page.
`reference.docx` in the working directory gives the page, and without it
the page is A4 with margins of 2.54 cm. A value, such as
`1.23 (0.98 to 1.54)`, `1 in 25` or `XX (XX to XX)`, stays on one line,
and so does each word and each label such as `95% CI` and `(n = 1,509)`.
In a cell with other text, write an interval with `to` and a negative
number with the minus sign U+2212, as in `HR 1.21 (1.05 to 1.40)`. Then
no line breaks inside the interval. After a dash or a hyphen, a line can
break. All of this holds for a font that is no wider than Arial, such as
Calibri, Aptos or Times New Roman. The spare room goes first to the
columns whose body cells still wrap, then to those whose header still
wraps, and then to all columns equally. So a long header wraps before a
row does.

The text has 9 pt. A table that does not fit gets 8 pt, and else
`word_table()` stops and names the widest column.

**Alignment.** A column with a value is on the right when more than half
of its cells with text count. A value counts, and so do `Reference`,
`Ref.`, `NA`, `-` and an en dash. Another text of that column, such as
`Not estimable`, is then on the right too. The first column of a table
with groups stays on the left, so that its indent shows the group.

**The Markdown table.** The columns of `group` are its first columns.
The name of a spanner is in the name of the column, such as
`6 weeks: Mean`.

Write `word_table()` in a chunk of its own, not in a list, a callout or
a chunk whose label starts with `tbl-`.
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
stops on a table in such a place.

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
[`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)

## Examples

``` r
rates <- data.frame(
  Set = c("Women", "Women", "Men", NA),
  Outcome = c("Low mood", "Poor sleep", "Low mood", "All"),
  `n (%)` = c("12 (4.1)", "30 (10.2)", "9 (3.8)", "51 (6.1)"),
  P = c("0.21", "<0.001", "0.48^a^", ""),
  check.names = FALSE
)
word_table(
  rates,
  caption = "**Table 1.** Made-up rates.",
  note = "^a^ Exact test.",
  group = "Set",
  spanners = list("6 weeks" = c("n (%)", "P"))
)
#> 
#> 
#> **Table 1.** Made-up rates.
#> 
#> | Set | Outcome | 6 weeks: n (%) | 6 weeks: P |
#> | :--- | :--- | ---: | ---: |
#> | Women | Low mood | 12 (4.1) | 0.21 |
#> | Women | Poor sleep | 30 (10.2) | \<0.001 |
#> | Men | Low mood | 9 (3.8) | 0.48^a^ |
#> |  | All | 51 (6.1) |  |
#> 
#> ^a^ Exact test.
```
