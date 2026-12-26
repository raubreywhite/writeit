# Set up the files of a manuscript

This article is for the person or the AI agent that sets up the files of
a paper. The next step is [to build a
draft](https://www.rwhite.no/writeit/articles/build-and-check-a-draft.md).

## One whole manuscript file

This is a complete `.qmd` file, with one number, one figure, one table
and one reference:

```` markdown
---
title: A made-up paper
engine: knitr
format: {docx: default, gfm: {wrap: none}}
bibliography: references.bib
---

```{r}
#| include: false
values_file <- "../../../../results/v001/blocks.qs2"
blocks_file <- "../../../blocks.R"
number <- function(name, ...) {
  return(writeit::txt(name, ..., path = values_file, blocks_file = blocks_file))
}
```

# Abstract

A made-up score rose over three weeks.

# Introduction

An earlier made-up study found a rise of the score [@doe2020].

# Methods

## Study population

We made up the scores of 100 people.

## Statistical analysis

We fitted a linear model.

# Results

The slope was `r number("slope")` per week. Figure 1 shows the curve. Table 1 gives the weeks.

![Figure 1. The curve.](../fig_1_curve.png)

```{r}
#| echo: false
writeit::word_table(
  "tab_1_weekly",
  caption = "**Table 1.** The mean of each week.",
  path = values_file,
  blocks_file = blocks_file
)
```

# Discussion

The score rose.

## Strengths and limitations

The data are made up.

# References

::: {#refs}
:::
````

- **The header.** Keep the lines `engine` and `format` as they are. The
  section “The layout of a project” gives the reasons.
- **The name of the file.** The main file is `manuscript.qmd`.
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  gives only `manuscript.docx` double line spacing and line numbers, and
  each other file single spacing and no line numbers. Each page of each
  Word file gets its number in the footer, unless `reference.docx` has a
  page number.
- **The first chunk** holds the paths of the values and of the blocks
  file. Its function `number()` gives one number of a block, so no other
  line repeats the paths.
- **The headings** are the default list of a new pbn project. The
  section [“The sections and their
  limits”](https://www.rwhite.no/writeit/articles/build-and-check-a-draft.html#the-sections-and-their-limits)
  tells how to change the list.
  [`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
  also fails a manuscript without “Methods”. It fails one without
  “Discussion”, or whose Discussion has no heading with the word
  “limitation”.
- **The number** is the block `slope`, the figure is that of the block
  `curve`, and the table `tab_1_weekly` is that of the block `weekly`.
  The next section declares the three blocks.
- **The captions** start with “Figure 1.” and “Table 1.”. The text cites
  both.
- **The reference** `@doe2020` is an invented entry of the file
  `references.bib`. Delete the entry and its sentence when you add your
  first real reference.

Copy both files into the first draft, and then write your own text:

``` r
resources <- "manuscript/built/v001_m01/resources"
dir.create(resources, recursive = TRUE)
file.copy(
  system.file("example", c("manuscript.qmd", "references.bib"), package = "writeit"),
  resources
)
```

## The layout of a project

These are the paths of a project with the analysis version `v001` and
its first draft `m01`:

``` text
results/v001/results.qs2                  the results file, from write_results()
results/v001/output/                      the figures and tables of the analysis and of draw_blocks()
results/v001/output.drawn.tsv             the record of the files that draw_blocks() wrote
manuscript/blocks.R                       blocks <- list(...), one block() for each set of numbers
manuscript/formatters.R                   the formatters of the project, such as those of its tables
results/v001/blocks.qs2                   the raw values of the blocks, from make_blocks()
manuscript/images/                        the images that a person made, for external()
manuscript/display.md                     the display plan of stage 1
manuscript/built/v001_m01/                a draft: the .docx files and the copies of the outputs
manuscript/built/v001_m01/resources/      the sources of the draft: the .qmd files and reference.docx
manuscript/manual/v001_m01_AB.docx        the edit of draft m01 by the coauthor AB
guidelines/strobe.yml                     a reporting checklist, read by read_guidelines()
writeit.yml                               extends: writeit_2026_12_22
CHANGELOG.md                              the changelog of the drafts
```

The analysis writes `results/v001/results.qs2` with
[`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md).
That function creates the folder and adds a manifest with the version
label, the md5 of each source file and the package versions.
[`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)
gives its arguments: `source_md5` has no default, so give the md5 of
each source file.
[`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)
runs
[`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md)
first and writes no file after a FAIL. The version label MUST be the
name of the folder, here `v001`. The rule `results_contract` of
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
fails another label, and it fails `NA`.

The file `manuscript/blocks.R` assigns `blocks`, a named list. Each
[`block()`](https://www.rwhite.no/writeit/reference/block.md) call names
a function of the results object, a formatter and the checklist items
that the block answers, such as `items = "strobe:16a"`. The function
returns a data.frame of raw numbers, never a formatted string. For a
figure of more than one table, it MAY return a named list of
data.frames.

A definition of `manuscript/blocks.R` is drawing code when its name
starts with `draw_`, in any case, such as `draw_theme()` or
`DRAW_COLOURS`. Each other definition is value code. Value code MUST NOT
name a `draw_` definition. When the function of a
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md) is a
name, that name MUST start with `draw_`.

[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
runs each block on the results file and writes the raw values to
`results/v001/blocks.qs2`. It writes no file when a block gives an error
or an invalid value.

``` r
writeit::make_blocks(
  "results/v001/results.qs2",
  "manuscript/blocks.R",
  "results/v001/blocks.qs2"
)
```

Run it in the top folder of the project, or give that folder as `home`.
A block can call the functions and the constants of the analysis files,
which are the files that `source_md5` of the manifest names. Only a file
whose top level holds only functions and constants runs, and a script
does not. The help page of
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
tells what counts as a constant, and when to give `run_all = TRUE`.

[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
also stamps the values. The stamp binds them to three things:

- **The results file.** When its md5 changed,
  [`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  and
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  stop, and the rule `check_blocks` fails.
- **The value code of `manuscript/blocks.R`.** The same functions stop
  when it changed. A change of drawing code makes the figures and the
  tables old, and no number.
- **The analysis files.** When one changed, the rule `results_current`
  fails, and
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  and
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  stop. Run the analysis again, and then both functions.

The top level of `manuscript/blocks.R` holds only functions, constants,
such as `DRAW_COLOURS <- c(a = "red")`, and one `blocks <- list(...)`.
Another top-level call, such as
[`library()`](https://rdrr.io/r/base/library.html), stops
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
and each reader. The help page of
[`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md)
gives the whole shape.

A block can declare a
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md) or a
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md).
A block with only a figure needs no `format`, and
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md) stops on it:

``` r
blocks <- list(
  slope = writeit::block(
    function(results) return(results$slope),
    format = "ci",
    items = "strobe:16a"
  ),
  curve = writeit::block(
    function(results) return(results$curve),
    figure = writeit::figure("fig_1_curve", function(x) {
      return(
        ggplot2::ggplot(x, ggplot2::aes(x = week, y = surv)) +
          ggplot2::geom_step()
      )
    }, formats = "png")
  ),
  weekly = writeit::block(
    function(results) return(results$weekly),
    format = "weekly",
    table = writeit::table_sheet("tab_1_weekly")
  )
)
```

Give a figure of a Word file `formats = "png"`. The default is a PDF,
which Quarto puts into the `.docx` as a PDF, and not as an image format
of Word. A PDF embeds its fonts, and needs an R with cairo. The function
of a figure returns a ggplot, a patchwork or a grob, such as a gtable.

**Each numbered figure and table that the text cites needs its own
block.** A table has a block with a
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md),
also a table of the supplement, such as `table_sheet("tab_s1_codes")`
for Supplementary Table 1. The rule `display_numbering` fails a cited
item that the output folder does not have.

A figure or a table that a person made, such as a flow chart, has a
block with an
[`external()`](https://www.rwhite.no/writeit/reference/external.md). The
block needs no function of the results, and it has no value:

``` r
flow = writeit::block(
  figure = writeit::external(
    "fig_2_flow",
    "The flow chart, drawn by the lead author.",
    file = "manuscript/images/flow.png"
  )
)
```

[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
writes the note as `fig_2_flow_external.txt`, and copies the image as
`fig_2_flow.png`. A table that you type in the `.qmd` has an
[`external()`](https://www.rwhite.no/writeit/reference/external.md) with
a name such as `tab_2_codes` and no `file`. Type it as a data.frame, and
give that to
[`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md).

**A category whose parts add up to a total declares them with `parts`.**
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
stops when the counts do not add up, or when a part of `levels` is
absent:

``` r
cohort = writeit::block(
  function(results) return(results$cohort),
  format = "cohort",
  table = writeit::table_sheet("tab_2_cohort"),
  parts = list(
    n = "n",
    total = "total",
    by = "variable",
    part = "level",
    levels = list(education = c("Low", "High", "Missing"))
  )
)
```

Each value of `n`, `total`, `by` and `part` is a column of the
data.frame that the function returns. Give a part without persons the
count 0, and give missing data a part of their own.
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
also stops on a masked count such as `<5`. The help page of
[`block()`](https://www.rwhite.no/writeit/reference/block.md) describes
each field.

The formatter of a
[`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md)
MUST return a data.frame. No house formatter does, so the project writes
it in `manuscript/formatters.R`:

``` r
weekly <- function(x) {
  return(data.frame(
    Week = as.character(x$week),
    Mean = writeit::house_formatters()$ci(x)
  ))
}
```

The top level of `manuscript/formatters.R` holds only functions and
constants, each name once. A figure can call them too, and a value
function cannot. No analysis file and no run script MAY assign or use
one of its names, or a name of `manuscript/blocks.R`: `blocks_list`
fails it. So a formatter with the name `weekly` fails when the analysis
has a variable `weekly`. Give the formatter a name such as
`weekly_table` then. A project formatter wins over the house formatter
of the same name.
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
and
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
find the file beside `manuscript/blocks.R`. Give another path as
`formatters_file`.

[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
draws each figure from the values. For these blocks, it writes
`fig_1_curve.png`, `data_behind_figures.xlsx` and `tables.xlsx` into the
output folder:

``` r
writeit::draw_blocks(
  "results/v001/blocks.qs2",
  "manuscript/blocks.R",
  "results/v001/output"
)
```

A second run writes a file again only when something that it shows can
be old. The help page of
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
tells what that is. The rule `drawings_current` fails an old file, also
in a project without a draft. It also fails a file `fig_*` or `tab_*`, a
`tables.xlsx` or a `data_behind_figures.xlsx` of the output folder that
no block has.
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
stops when a file that it needs to write or remove is not as it wrote
it. So the analysis MUST NOT write a workbook of the same name into that
folder.

**Give a block a name without a figure or a table number,** such as
`curve`. To give the figure a new number, change only `fig_1_curve` in
[`figure()`](https://www.rwhite.no/writeit/reference/figure.md) and run
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
again. The values stay current, and
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
removes its files with the old number. A new name of a block needs a new
run of
[`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md).

When the manifest has `fake = TRUE`, the name of each figure and
workbook starts with `fake_data_`, such as `fake_data_fig_1_curve.png`.
The first
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
on real values removes these files. A draft that reads fake values gets
a warning from the rule `draft_is_real`. It fails `real_values_used` as
soon as real values of its version exist. Then change the paths in the
`.qmd` files and render the draft again.

Some projects have only `blocks.qs2`, because the results file stays on
a server. Such a project gives `blocks_only = TRUE` to
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
and
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md).
It sets `blocks_only: true` in `writeit.yml` for the rules
`results_contract`, `results_current`, `check_blocks` and
`methods_no_results`. The value code is still compared, and
`results_current` compares the source files with the stamp.

The `.qmd` file of the section “One whole manuscript file” shows how a
block goes into the text:

- **A number.** The function `number()` of the first chunk, in inline R
  code, calls [`txt()`](https://www.rwhite.no/writeit/reference/txt.md).
  [`txt()`](https://www.rwhite.no/writeit/reference/txt.md) formats the
  raw value of one block with its formatter and returns one cell as a
  string. The argument `row` picks the row, 1 by default. The argument
  `col` picks the column when the formatter returns a data.frame with
  more than one column.
- **A table.**
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md),
  in an R chunk, takes the name of a
  [`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md),
  such as `"tab_1_weekly"`. The section “Tables” tells more.
- **A figure.** The path of the image is `../` and the name of the file
  in the output folder.
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  copies that file to the top of the draft. Describe the figure with
  `fig-alt` for a reader who cannot see it, as in
  `![Figure 1. The curve.](../fig_1_curve.png){fig-alt="The score rises each week."}`.
  A `fig-alt` needs Quarto 1.11.7 or newer, because an older one leaves
  it out of the Word file. Without `fig-alt`, and in a draft with a
  comment or a tracked change, the hidden description is the caption.

Do not copy a figure into `resources/`, and do not read one from another
draft. Such a copy stays old when the results change, so the rule
`image_paths` fails each other image path.
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
stops when an image is absent.

A house formatter prints no unit, apart from `effect`. For a difference
in percentage points, multiply the values by 100 in the function of the
block. Then write the unit with a formatter of the project, here for
`"−2.1 percentage points (95% CI −3.4 to −0.8)"`:

``` r
points_ci <- function(x) {
  text <- writeit::house_formatters()$ci(x)
  return(sub(" (", " percentage points (", text, fixed = TRUE))
}
```

### Tables

Write each table with
[`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md),
also a table that you type.
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
stops on a Markdown table, on
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) and on a
table of another package. This example has groups of rows, a header cell
over two columns and a note:

``` r
writeit::word_table(
  "tab_2_outcomes",
  caption = "**Table 2.** Outcomes at 6 weeks.",
  note = "The odds ratios are adjusted for age.",
  group = "Set",
  spanners = list("6 weeks" = c("n (%)", "Odds ratio (95% CI)")),
  path = values_file,
  blocks_file = blocks_file
)
```

- **Groups.** The formatter returns the group of each row as a column,
  here `Set`. A total has `NA` there.
- **A wide table** gets a page of its own with `landscape = TRUE`. Do
  not write `::: landscape` around it.
- **Text in a cell** can have `**bold**`, `*italic*`, `^superscript^`,
  `~subscript~`, `[highlight]{.mark}` and `<br>` for a new line.
- **An interval beside other text.** In a cell such as
  `HR 1.21 (1.05 to 1.40)`, write the interval with `to`, and a negative
  number with the minus sign −. A line can break after a hyphen.
- **The widths, the side and the font.** The help page tells how
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md)
  sets the widths and the side of the columns. It also tells which fonts
  keep a number on one line.
- **The place.** Put the chunk directly in the text, not in a list or a
  callout. Do not give it a label that starts with `tbl-`.
- **The page.**
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  starts a new page before a table or a figure that directly follows
  another one. So write no page break between them.

### The header of the file

The header has `format: {docx: default, gfm: {wrap: none}}`. `gfm`
writes the rendered `.md` beside the `.docx`.
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
and the text rules of
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
read that `.md`. Without one of the two formats,
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
stops.

`wrap: none` keeps each paragraph and each caption on one line of the
`.md`. Without it, Pandoc breaks them over lines.
[`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
and
[`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md)
read line by line, so they miss a pointer or a phrase that goes over a
line break.

The header also has `engine: knitr`. Without it, Quarto does not run the
inline R code of a file that has no R chunk, and the render does not
stop.

Quarto renders the `.qmd` with `resources/` as the working directory, so
the paths go up from `resources/` to `results/` and to `manuscript/`. A
draft names one values file, with its whole path and only in files at
the top of `resources/`: the `blocks_values` of
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md).
The rule `built_reads_own_version` of
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
fails each other piece of text that holds `.qs2` in the `.qmd` and `.R`
files of `resources/`, also in a comment. So the record of the draft
tells whether its values are fake.

A draft is a folder `manuscript/built/v001_m01/`: the analysis version,
then the number of the draft. The top of the draft holds only the
`.docx` files, the copies of the outputs, the folder `resources/` and
the manifest of
[`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md).
The `.docx` files include the checklist tables `checklist_<id>.docx` of
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md).

A coauthor returns an edited draft as
`manuscript/manual/v001_m01_AB.docx`. `AB` is the initials of the
coauthor: 2 to 4 capital letters, with an optional digit after them. An
optional `_si` before `.docx` marks the supplement. The rule
`draft_names` of
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
checks the name of each draft folder and the name of each coauthor file.

A Word file that exists before the first draft goes into
`manuscript/manual/` too, as `v001_m00_AB.docx`. Draft `m01` is then the
first draft that writeit builds. A project MAY have only Word files. The
rules on the draft folder then give SKIP, and the rules that read a
manuscript read the newest Word file.

In one round of edits, each coauthor edits the same draft `mK`. The next
draft `m(K+1)` includes the edits of each coauthor file of that round.
Its entry in `CHANGELOG.md` names each coauthor file.
