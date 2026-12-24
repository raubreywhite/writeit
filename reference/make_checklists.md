# Write the filled-in checklist of each reporting guideline

`make_checklists()` writes one Markdown table for each checklist file
`<guidelines>/<x>.yml`, with the status of each item in the manuscript.
An item gets `numbers found` only when each formatted string of each
block that names it occurs in the manuscript text.

## Usage

``` r
make_checklists(
  folder,
  guidelines = "guidelines",
  blocks_file,
  blocks_values,
  home = ".",
  manuscript = NULL,
  keys = c("not_applicable", "reported_in"),
  layout = "resources",
  rendered = TRUE,
  formatters_file = NULL,
  manifest = file.path(folder, "built.frozen.md5"),
  results_file = NULL,
  blocks_only = FALSE
)
```

## Arguments

- folder:

  The draft folder, relative to `home`, such as
  `"manuscript/built/v001_m01"`.

- guidelines:

  The folder of the checklist files, relative to `home`.

- blocks_file:

  The R file that assigns `blocks`, relative to `home`.
  `make_checklists()` parses it and does not run it.

- blocks_values:

  The blocks file that
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  wrote, relative to `home`.

- home:

  The top folder of the project.

- manuscript:

  `NULL`, or the path of one `.md` or `.docx` file, relative to the
  working directory. `NULL` reads the `.md` files of the draft, see
  Details.

- keys:

  The item keys beyond the base schema that an entry MAY have, as in
  [`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md).

- layout:

  `"resources"` or `"flat"`, see Details.

- rendered:

  `TRUE` or `FALSE`. With `TRUE`, a `.md` file of the draft counts as
  manuscript text only when a `.qmd` file of the same stem is next to
  it.

- formatters_file:

  The R file of the project formatters, relative to `home`. `NULL` takes
  `formatters.R` beside `blocks_file` when it is there.
  [`txt()`](https://www.rwhite.no/writeit/reference/txt.md) gives its
  shape.

- manifest:

  The manifest of
  [`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md),
  relative to `home`, or `NULL`. `make_checklists()` stops when this
  file exists. `NULL` skips this check.

- results_file:

  The results file that the values come from, relative to `home`. `NULL`
  takes the file that the stamp names.

- blocks_only:

  As in
  [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md).

## Value

The table of all checklists, invisibly. It is a data.frame with one row
per item and the columns Guideline (the key `id`), Section, Item,
Recommendation, Reported in and Status. Its cells are the text without
the Markdown escapes of the files.

## Details

The items come from
[`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md).
A block names its items in the argument `items` of its call
[`writeit::block()`](https://www.rwhite.no/writeit/reference/block.md)
in `blocks_file`.

The formatted strings of a block are its formatted value, as
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md) gives it: the
raw value of `blocks_values`, through the formatter of the block. A
formatter that returns a character vector gives each element. A
formatter that returns a data.frame gives each cell of each row, row by
row, with each cell as
[`as.character()`](https://rdrr.io/r/base/character.html) gives it. An
`NA` cell gives no string, because
[`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md)
shows it as an empty cell. An `NA` in a character vector is never found.
A block without a `format` gives no string.

With `layout = "resources"`, the manuscript `.md` files are in
`<folder>/resources/`, the layout of
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md).
With `layout = "flat"`, they are at the top of `folder`. The files
`checklist_*.md` and the output copies of
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
are never manuscript text.

The text of a `.md` file is its lines. A heading is a line that starts
with 1 to 6 `#` and a space, outside a fenced code block. The text of a
`.docx` file is in `word/document.xml`. Each paragraph `<w:p>` is one
line, the contents of its `<w:t>` runs joined with no space. A heading
is a paragraph whose style `w:pStyle` starts with `Heading`. The text
before the first heading of a file is under the name of the file.

The search compares the visible text. It reads each string as a cell of
[`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md),
so HTML in a string is text, apart from `<br>`. It normalises the text
of the manuscript in 7 steps, in this order:

1.  It reads a Markdown backslash before a punctuation mark as that
    mark. The next steps do not take the mark for a tag or for emphasis.

2.  It removes the stars of `**bold**` and `*italic*`, as CommonMark
    reads them.

3.  It changes `<br>`, `<br/>` and `<br />` to a space.

4.  It removes each other HTML tag: `<`, a letter, then letters and
    digits, and optional attributes after a space, then `>` or `/>`.

5.  It decodes `&lt;`, `&gt;`, `&nbsp;` and `&amp;`.

6.  It changes U+00A0 and U+2009 to a space, and each run of white space
    to one space.

7.  It trims the ends.

Pandoc before 3.9.0.2 writes the text `&amp;` of a cell without a
backslash. So the search finds a string with one of the three codes
`&lt;`, `&gt;` and `&amp;` also when the text holds its sign. A cell
with the text `&nbsp;` MAY then count as missing.

It keeps the minus sign U+2212 and the case of each letter. So the
Markdown `p \< 0.001` matches the string `p < 0.001`, `A\|B` matches
`A|B`, and `H<sub>2</sub>O` matches `H~2~O`.

A string is found when it occurs in the text of all files, joined line
by line. A Word comment and a tracked deletion are no text. A number at
its start or its end MUST be the whole number of the text: `5%` is not
in `95%`, and `1.23` is not in `11.234` or in a negative number. A space
before a group of three digits is a thousands separator, so `123.4` is
not in `1 123.4`. A dash directly after a digit, `%` or a closing
bracket is a range, so `-12.5%` is not in `5%-12.5%`, and `12.5%` is.

The column Reported in names headings, joined by `; `. It names a
heading when its section holds one of these:

- the caption of a numbered figure or table of a block of the item, such
  as "Table 1. Weekly rates." for `table_sheet("tab_1_weekly")`.

- a string of the item that is a result, as the rule
  `methods_no_results` of
  [`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
  tells it. Another string, such as the label "a" or the count "37",
  names no heading, because many sections can hold it.

In the `.docx`, a heading of another file than the main one has the stem
of its file in front, such as `supplement: Methods`. A stem that ends in
`_si`, such as `manuscript_si`, gives `supplement:` too. The main file
is `manuscript.md`, or else the first file.

For each checklist, `make_checklists()` writes the table
`checklist_<id>.md`:

- With `layout = "flat"`, it writes `<folder>/checklist_<id>.md`, and no
  other file.

- With `layout = "resources"`, it writes
  `<folder>/resources/checklist_<id>.md` and
  `<folder>/checklist_<id>.docx`. Pandoc writes the `.docx` with the
  same text. Its table is that of
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md),
  with each column on the left. Its styles and its page are those of
  `<folder>/resources/reference.docx` when that file exists. A journal
  gets this `.docx`: it names no file and no folder. Each page has its
  number, unless `reference.docx` has a page number in a header or a
  footer. The `.md` is for the project, and names its sources above the
  table. Pandoc comes from
  [`rmarkdown::pandoc_convert()`](https://pkgs.rstudio.com/rmarkdown/reference/pandoc_convert.html)
  when rmarkdown finds it, and else from `quarto pandoc`. It adds both
  files to the record of
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md).

The table has the columns Section, Item, Recommendation, Reported in and
Status. The Status is one of:

- `numbers found`: a result item, and each string of each of its blocks
  occurs in the text. A reader still confirms that the text answers the
  item.

- `numbers missing: <string>`: a result item, and `<string>` is the
  first string that the text does not hold.

- `no number`: a result item whose blocks give no formatted string, such
  as a block with only a figure. A reader checks the item.

- `no block`: a result item that no block names.

- `reported`: a prose or an author item whose entry has the key
  `reported_in`. Its value goes in the column Reported in.

- `to fill`: a prose or an author item without the key `reported_in`.

- `not applicable: <reason>`: an item whose entry has the key
  `not_applicable`. `make_checklists()` reads no block of such an item.

`make_checklists()` stops in each of these cases:

- `manifest` exists.

- a checklist file breaks the schema of
  [`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md).

- an entry has a key `not_applicable` or `reported_in` that `keys` does
  not name.

- one of these two keys holds the name of a file of the draft, such as
  `supplement.docx`. A journal gets the text, so write
  `supplement: Methods`.

- `blocks_file` does not have the shape of
  [`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md).
  The message gives the line.

- a block names a result item, and
  [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md)
  stops on `blocks_values`.

- there is no manuscript file. With `rendered = TRUE`, that is a
  `<stem>.md` with a `<stem>.qmd`, other than `checklist_*.md`.

- `layout = "resources"`, and neither rmarkdown with Pandoc nor Quarto
  is there to write the `.docx`.

## See also

Other drafts:
[`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md),
[`read_rendered()`](https://www.rwhite.no/writeit/reference/read_rendered.md),
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)

## Examples

``` r
home <- tempfile()
dir.create(file.path(home, "guidelines"), recursive = TRUE)
writeLines(
  c(
    "id: guide",
    "title: A guide",
    "items:",
    "  - item: \"1a\"",
    "    section: Results",
    "    topic: Effect",
    "    kind: result",
    "    text: Give the effect"
  ),
  file.path(home, "guidelines", "guide.yml")
)
writeLines(
  c(
    "blocks <- list(",
    "  effect = writeit::block(",
    "    function(results) return(results$effect),",
    "    format = \"ci\",",
    "    items = c(\"guide:1a\")",
    "  )",
    ")"
  ),
  file.path(home, "blocks.R")
)
run <- file.path(home, "run.R")
writeLines("# The run script.", run)
write_results(
  list(effect = data.frame(est = 0.8, lo = 0.46, hi = 1.16)),
  file.path(home, "results.qs2"),
  version = "v001",
  source_md5 = c(run.R = unname(tools::md5sum(run)))
)
make_blocks(
  file.path(home, "results.qs2"),
  file.path(home, "blocks.R"),
  file.path(home, "blocks.qs2"),
  home = home
)
dir.create(file.path(home, "draft"))
writeLines(
  c("# Results", "", "The effect was 0.80 (95% CI 0.46 to 1.16)."),
  file.path(home, "draft", "paper.md")
)
out <- make_checklists(
  "draft",
  blocks_file = "blocks.R",
  blocks_values = "blocks.qs2",
  home = home,
  layout = "flat",
  rendered = FALSE
)
out$Status
#> [1] "numbers found"
unlink(home, recursive = TRUE)
```
