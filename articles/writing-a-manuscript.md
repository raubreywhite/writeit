# Writing a manuscript

## Introduction

This article tells a person or an AI agent how to write a manuscript
from an analysis with the functions of writeit. It applies to each
journal that has a writing guide. The section “Design notes” adds what
is specific to a design.

A manuscript is built from one results file. Every result in the text
comes from a block, which reads the results file. Nobody types a result.
The one exception is a constant of a package, such as the length of a
time window. The `.qmd` computes it from the package that made the data.
Every requirement comes from the journal’s writing guide and the
reporting checklist. Every change to a coauthor’s text has a reason.

The work has two stages, with a stop between them. Stage 1 decides what
the paper shows. Stage 2 writes it, in the sections from “Stage 2:
write” to “Deliver the draft”. Do not write manuscript prose in stage 1.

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
  section “The sections and their limits” tells how to change the list.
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

`writeit.yml` names the dated rule set that
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
uses.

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
  another one. So write no page break between them. Several images with
  one caption below the last one are one figure.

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

The display plan is `manuscript/display.md`.

## The fixed rules

These rules hold for every journal and every design. Seven of them also
apply to every writing guide, and other documents quote them word for
word. This article gives them verbatim:

1.  No specification version, result version, enrollment or
    emulated-trial id, variable or column name, or file, folder, job or
    pipeline name appears in the manuscript, the supplement or any
    submitted file.
2.  A manuscript has one version: the one submitted. It never compares
    its results with an earlier draft, a rejected submission or an
    earlier analysis of the same study. The Discussion compares with the
    published literature only.
3.  Write the abstract last, then the title and keywords.
4.  Count the words of the main text with a script, by the counting rule
    of the journal, and cut to its limit.
5.  An effect claim says “statistically significant” or “not
    statistically significant”, with its p-value in the same clause: “no
    statistically significant difference (p = 0.28)”. If a measure has
    no p-value, give its confidence interval and use neither phrase.
6.  Every relative measure has its absolute measure beside it. The
    absolute measure is on the left in tables and forest plots.
7.  No em dash appears in any submitted text.

These rules apply too:

- **Proportion.** Before you raise a point, add a qualifier or list a
  detail, ask whether a reader or a reviewer would miss it. If not,
  leave it out.
- **Short labels.** Give a short label and the author’s definition, not
  each code of a diagnosis range.
- **Limits of proportion.** Never use this rule to drop a checklist
  item, weaken a result, cut a positive finding or keep a false
  sentence.
- **Strength of evidence.** State each result at the strength that the
  evidence supports, no stronger and no weaker. Add no hedge, limitation
  or apology that a reviewer would not ask for.
- **Strengths first.** Lead with what the method does well when the
  numbers show it, and then state what it does less well.
- **The text of a coauthor.** Do not change its voice. Do not replace a
  defensible positive interpretation with a negative one.
- **Provenance stays in the repository:** the manifest, the check script
  and the commit. Rule 1 holds also when a journal guide or a rubric
  asks for such a version.
- **Every factual sentence has a source:** the results file, the data,
  the specification or a paper that someone read. If there is no source,
  write `[VERIFY]` and tell the lead author.
- **State the base with each number:** which persons, after which step.
  Write “812 (complete cases, after exclusion 3)”, never “812” alone.
- **The same fact reads the same** in the Methods, the Discussion, the
  supplement and the SAP. Take a result that occurs twice from one
  block.
- **Two papers that state the same fact** SHOULD use the same sentence,
  copied from one source.
- **Events are counts, and rates are estimates.** In a weighted
  analysis, give the observed, unweighted number of events in each arm,
  in the text and in the tables.
- **The observed number stays** when a journal guide or a template asks
  for weighted events.
- **Weighted rates.** Give the weighted rate beside the events, and say
  in a table note that the rates are weighted.
- **Open notes to a coauthor are red and start with `NOTE:`.** Write
  them as `[NOTE: ...]{custom-style="Note"}`, a red style that
  [`make_styles_docx()`](https://www.rwhite.no/writeit/reference/make_styles_docx.md)
  adds when the coauthor’s file has none.
- **Two open-note forms only.** An open note is a red `NOTE:` or
  `[VERIFY]`, never a bare bracket or another label. A submitted version
  holds no open note, and no block with versions, dates or contributors
  of the draft.
- **No bullet list and no numbered list in the main text.** Use a list
  only where the journal asks for one in a named place.
- **The supplement and the SAP MAY use lists.**
- **The Discussion opens on the main finding,** in one or two sentences.
  It does not repeat the Results.
- **Prose.** A sentence has at most 20 words in an instruction and at
  most 25 in a description. Markdown has no hard line wraps.
- **No mannered prose.** Say the thing plainly, in the main text, the
  supplement and generated table text. The section “Prose patterns”
  lists the shapes to remove.
- **Ask the lead author before each judgement call:** the primary
  estimand, the contrasts to show, an arguable coauthor sentence, and
  whether to add a limitation. First read the closed issues, the emails
  and the decision files of the project, and ask only what is open.

## Stage 1: overview and display plan

Stage 1 ends with an approved display plan.

Read the inputs in this order:

1.  **The journal’s writing guide.** It gives the rules of the journal,
    its submission limits, the plan of the paper and a rubric of
    criteria. It MUST exist before you write. If the journal has no
    writing guide, stop and write one first. Do not write to a journal
    from memory.

2.  **The reporting checklist.** The project holds it as a checklist
    file `guidelines/<id>.yml`. Compare its items with the original
    statement paper.
    [`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md)
    gives the keys of that file.

    [`writeit::get_guideline()`](https://www.rwhite.no/writeit/reference/get_guideline.md)
    lists the checklists of
    [rwhite.no](https://www.rwhite.no/guidelines.html).
    `writeit::get_guideline("strobe")` downloads one to
    `guidelines/strobe.yml`, and stops when that file is there with
    other content. For another checklist, write the file yourself. No
    other function of writeit downloads a file.

    Give an item that the paper does not need the key `not_applicable`,
    with the reason. This is an entry of `guidelines/strobe.yml` with
    the key:

    ``` yaml
      - item: "16b"
        section: "Results"
        topic: "Main results"
        kind: result
        not_applicable: "No continuous variable was categorized."
        text: "(b) Report category boundaries when continuous variables were categorized"
    ```

    Each kind of item MAY have the key `not_applicable`: `result`,
    `prose` and `author`.

    A prose or an author item gets the key `reported_in`, with the place
    in the paper as you want to print it. The checklist then has that
    text in the column Reported in, and no function compares it with the
    headings:

    ``` yaml
      - item: "5"
        section: "Methods"
        topic: "Setting"
        kind: prose
        reported_in: "SAP, Section 2"
        text: "Describe the setting, locations, and relevant dates"
    ```

    Some checklists have entries for one design only. The key `designs`
    at the top of the file lists the designs. Pick one with the key
    `design` below it, and the items of the other designs go away:

    ``` yaml
    designs: [cohort, case-control, cross-sectional]
    design: cohort
    ```

    The rule `guidelines_covered` gives a WARN for each result item
    without a block and without the key `not_applicable`. The WARN stays
    until a block names the item in `items`, or the item gets the key
    `not_applicable`.

3.  **The design notes** of the section “Design notes”, and the notes of
    the project when it has its own.

4.  **The results file and its specification.** The specification is the
    file of settings that produced the results, such as the eligibility,
    the outcomes and the contrasts. Read it. Check that the results file
    comes from the version that you read. This check is for you: the
    paper does not report the version.

5.  **The existing text.** Find the current manuscript, which a coauthor
    usually keeps as a `.docx`.

Then report to the lead author in four parts, in chat or in a short
note:

1.  **A results overview.** Give one line for each contrast, estimand
    and horizon: the primary absolute measure and the relative measure,
    with the events. Mark each estimate that the analysis withheld, and
    give the rule that withheld it. Put each negative control beside its
    outcome. Give the numbers without interpretation.
2.  **The story in three sentences:** the primary finding, what supports
    it, and what qualifies it.
3.  **A display plan within the cap of the journal.** Give one line for
    each main table, main figure and supplementary item. Each line says
    what the item holds and what it adds to the story. Move an item that
    adds nothing to the story to the supplement, or remove it, and give
    the reason.
4.  **The open judgement calls only,** each as a question that a reader
    understands without context.

After the lead author approves, write `manuscript/display.md`: one line
for each display item, in present tense. Then stop. Stage 2 follows this
file.

`manuscript/display.md` changes only with the approval of the lead
author. If stage 2 shows that an item cannot work, stop and ask. Record
each approved change in the file, with its date and its reason.

## Stage 2: write

The `.qmd` files read the results only through
[`txt()`](https://www.rwhite.no/writeit/reference/txt.md) and the
blocks. They never read person-level data, the saved objects of the
analysis or an exported workbook. So a draft renders without the data,
on any machine with the project files.

A reshaping step goes in the function of a block. If a needed result is
only in a workbook, change the analysis so that its results file holds
it.

Write each section by its state:

| Section state | What to do |
|----|----|
| Coauthor text exists, usually in the Introduction and the Discussion | Edit minimally. Change a sentence only when the results make it false or it breaks a fixed rule. Keep the rest verbatim, with its citations, and also each text that is published already. List each changed sentence, before and after. |
| No text exists, and the content is the lead author’s, such as the literature or the clinical implications | Write a plan from the writing guide: one bullet for each paragraph, with what it does and the checklist items it carries. Mark the plan for the lead author. Do not invent literature. |
| Methods and Results | Write them in full. The Methods and the SAP follow the sources of the design notes and the checklist, item by item. The Results and the supplement follow `manuscript/display.md`, item by item. The next four sections give the rules. Each result is a [`txt()`](https://www.rwhite.no/writeit/reference/txt.md) call. |
| Abstract, title, keywords and lay summary | Write them to the limits of the writing guide. Carry the checklist items that belong there. |

## Methods and SAP

A paper has three parts: the main Methods, a statistical analysis plan
(SAP) and the supplementary results. **There is no supplementary methods
section.** The SAP is a document of its own, such as `sap.qmd` in
`resources/`. It holds each detail that the main Methods leave out.

In this section and the next three, a rule without SHOULD or MAY is a
MUST.

### The main Methods

- **Order.** The Methods SHOULD give the design, the setting, the
  participants, the unit of analysis, the measurements and their timing.
  The comparison groups, the primary outcome and the secondary outcomes
  come next.
- **Each paragraph has one purpose.** [Araújo’s
  viewpoint](https://pmc.ncbi.nlm.nih.gov/articles/PMC3987331/) has a
  planning exercise, and its paragraph counts are suggestions.
- **Set the word limit of each section by the journal before you
  write.** To shorten, cut repetition first, and keep what a reader
  needs to judge bias, precision and reproducibility.
- **The opening paragraph of “Statistical analysis” MUST hold only what
  applies to every analysis, or to all but those that it names.** That
  is the adjustment set, the clustering, the order of global and
  individual tests, and the software.
- **Check each statement of that paragraph against the code,** and name
  each exception: “We clustered the standard errors by school, except in
  the laboratory models.”
- **Each analysis MUST have its own `###` subheading** below
  “Statistical analysis”, with one paragraph that points to its section
  of the SAP. An exploratory analysis says so in its heading: “Hours of
  sleep, exploratory”.
- **The Methods and the Results MUST use the same subheadings in the
  same order.**
- **The Methods SHOULD NOT cite a supplementary figure.** The Results
  cite them, so their numbers follow the order of the Results.
- **Name the model once.** Say what it estimates in the units of the
  outcome, what the comparison means and why it has its covariates.
- **Cover missing data, repeated observations, uncertainty and
  multiplicity** where they matter. The essential assumptions stay in
  the main Methods.
- **A detail of a method MUST survive when its sentence moves.** “A
  global Wald test” does not become “a global test”.
- **Software.** The main text names R and the analysis package with
  their versions, and does not cite them. The versions come from the
  manifest of the results file, because the version at the render can
  differ.

### The SAP

- **What it holds:** the model specifications, the estimators, the
  multiplicity families, the software and the code lists. A code list,
  such as the diagnosis codes of an outcome, is next to its definition,
  and has no column names.
- **The SAP describes the analyses as performed,** and it MAY be written
  after them. An analysis that was added after the results were seen is
  labelled post hoc or exploratory, in the SAP and in the main text.
- **Comparisons.** Group them as reported, and as planned but not
  reported, with a reason of one line. Do not use a table of amendments,
  and do not give a comparison a new number.
- **Preregistration.** If it is true, write “The study was not
  preregistered.” once.
- **Eligibility.** An inclusion criterion never stands among the
  exclusions. A washout period that the design requires is an inclusion
  criterion.
- **Risks with death as a censoring event** are net risks.
  “Cause-specific” is a name for hazards.
- **Pointers** have the form “SAP, Section 4”, or “SAP, Sections 4 to
  6”. No rule of
  [`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
  reads them, so when a section moves, correct each one and check that
  it lands on its topic.
- **Software citations.** The SAP cites R and each package from its own
  [`citation()`](https://rdrr.io/r/utils/citation.html). Cite the
  primary paper of a package when it has one, and else the first entry
  of its [`citation()`](https://rdrr.io/r/utils/citation.html).
- **Capitals in BibTeX.** Protect the capitals of a package title, as in
  `{{writeit}: File Contract Between an Analysis and Its Paper}`.

### Text about a package

- **Copy the definition.** When a package implements the definition of
  an exposure or an outcome, copy the methods text of that package,
  trimmed to the options in use. You MUST NOT write or paraphrase that
  text by hand.
- **Two reviewers check the copy** against the source of the package.
  They change nothing, and they do not see the reasoning of the writer.
- **A sentence that says what a package does MUST cite its source:** the
  vignette, the code or the rules table. Do not name the functions of a
  package in the text.
- **Numbers in that text** are constants of the package. Compute each
  one in the `.qmd`, from the version of the package that made the data.
- **A hidden chunk asserts each rule that code can check,** and stops
  the render when a sentence is false. The text MUST NOT claim a check
  that the chunk does not run.
- **Versions.** Name the version of the package that made the data, not
  the installed or the newest one. When nothing recorded it, say how you
  established it.
- **A limit attaches to one item.** “Homework and screen time, up to 3
  hours” reads as a limit on both. Write “screen time, up to 3 hours,
  and homework”.

## Results

- **Start with the population and its denominators.** Then give the
  estimate of the primary estimand with its reference, units and
  interval, and after it the secondary outcomes.
- **The abstract, the displays, the principal findings and the
  conclusion keep this sequence.**
- **Label each sensitivity, exploratory and post hoc analysis** as such.
- **State the size and the direction of the main differences.** Do not
  list significance tests, explain mechanisms or repeat each cell of a
  table in prose.

## The supplement

The rules for the prose of the main text apply to the supplement too.

- **The supplement holds only results:** tables, figures, their captions
  and notes, and the reporting checklists. A detail that depends on the
  data is a result, such as the number of exposed persons in each model.
- **A caption points to the SAP** and never explains a method. It MAY
  name the definitions and the adjustment variables.
- **A checklist item on the methods points to a section of the SAP,** in
  the key `reported_in`: “SAP, Section 4”.
- **Keep only sentences that add scientific information or that the
  journal requires.** Remove rhetorical questions, such as “What does
  Table S2 show?”.
- **Remove instructions to the reader and text on files or production,**
  such as “Open the second sheet of the workbook.”
- **A heading describes its content:** “Attrition by school”, not
  “Reading the results”.
- **Remove a display or a comment that repeats another one, and keep
  each distinct analysis.** Counts after each step can match a flow
  chart and still be the only source of a number.
- **Ask before you drop information that is nowhere else.**
- **Cite supplementary data by the label of the publication,** such as
  “Supplementary Data 1”, not by a file name.

## Displays

A reader MUST understand each table and figure without the text around
it.

### Titles, captions and notes

- **The title is short and descriptive.** The caption does not repeat
  it, and does not teach the reader how to read the display.
- **With each display, keep what it needs:** definitions, denominators,
  adjustment variables and measures of uncertainty.
- **A caption says which population a count describes,** such as
  eligible before the comparators were drawn, or enrolled.
- **Say what each colour represents.** Keep a positive screen apart from
  a diagnosis.
- **Abbreviations.** Define one at its first use in each document, and
  only when the document uses it again. Define it again in each caption
  that uses it, so a caption can move.
- **Respect the word limit of a caption.**
- **Captions are in the `.qmd`,** never in the saved figure. A figure
  has no title inside the plot.
- **Each display has one caption.** The text cites each display, for the
  first time in the order of the numbers, without a gap.
- **Add no symbol or note to a table that weakens the estimates of the
  study.** An asterisk reads as statistical significance, and a remark
  that a count is small repeats the count.
- **Give the interval of each estimate that has one in the results,**
  because the counts do not show the precision of a weighted estimate.
  For a rate without one, a table note says that the rates are point
  estimates.
- **Say in a note when the weights are extreme or an estimate is
  unstable.**

### Names, order and colours

- **The name of a group MUST be unambiguous.** “Both sports” can mean
  two groups or one group that plays both, so write “football and
  swimming”.
- **Define a short name** at its first use in the Methods, in each
  caption that uses it and at the top of the supplement. The abstract
  and the highlights use words.
- **One function maps the levels of the data to the display names.** Put
  it in `manuscript/formatters.R`, where the tables and the figures can
  call it.
- **One constant holds the colours by name.** Put it in
  `manuscript/blocks.R`, such as `DRAW_COLOURS`.
- **A comparison has one number, one name, one place in the order and
  one colour everywhere.** Take them from the table that defines the
  comparisons.
- **A sensitivity analysis has one name** in the SAP, the text and the
  tables. A label that the coauthors agreed on wins.
- **Name the reference** of the exposure, and that of the outcome where
  it has one. Label each alternative reference group.
- **A column header names the comparison and its number,** not an
  internal definition such as “definition 2b”.
- **A wrong label is ours to correct,** also when a package wrote it.

### Tables and figures

- **Comparisons against one reference** SHOULD stand in parallel
  columns, and related rows SHOULD have a section heading. Do not choose
  columns only by significance.
- **Tables that belong together have the same rows,** such as one table
  for each follow-up. You MAY split a table by follow-up when its width
  makes it hard to read.
- **The parts of a subtotal add up to it** before they are rounded.
- **Categories that exclude each other** SHOULD be one 100% bar for each
  group, with its denominator and all percentages. Say how you rounded.
- **Name the base of a percentage.** A percentage of all persons differs
  from a percentage of those with a positive screen.
- **The primary figure SHOULD stay focused.** Secondary plots MAY go to
  the supplement.
- **Keep a sensitivity analysis** only when it answers a question of its
  own.
- **Ratio axes.** A ratio axis is on the log2 scale, with symmetric
  breaks (0.5, 0.71, 1, 1.41, 2) and no zero.
- **Look at each saved figure** before you finish the draft.

## Build a draft

Run
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
first when a block has a figure or a table. Then three functions build a
draft, in this order:

``` r
draft <- "manuscript/built/v001_m01"
writeit::render_built(
  draft,
  blocks_file = "manuscript/blocks.R",
  blocks_values = "results/v001/blocks.qs2",
  output = "results/v001/output"
)
writeit::make_checklists(
  draft,
  blocks_file = "manuscript/blocks.R",
  blocks_values = "results/v001/blocks.qs2"
)
writeit::check_all()
writeit::freeze_built(draft)
```

Run
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
and the other steps of “Check the draft” before
[`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md).
Correct each finding and build the same draft again. After the freeze,
each correction needs a new draft number.

Before the build, put the `.qmd` files and `reference.docx` in
`manuscript/built/v001_m01/resources/`. Name the `.qmd` of the
supplement `<stem>_si.qmd`, such as `manuscript_si.qmd`. Its rendered
`.md` is then `manuscript_si.md`, and the rule `no_list_lines` lets a
file that ends in `_si.md` hold lists. It does the same for `sap.md`,
from the `sap.qmd` of the SAP. To use another pattern, set the parameter
`supplement` of `no_list_lines` in `writeit.yml`.

`reference.docx` is optional. Without it, Pandoc uses its own styles.
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
gives the file to Quarto, so the header of the `.qmd` does not name it.
Make `reference.docx` from the Word file of the coauthor with
[`make_styles_docx()`](https://www.rwhite.no/writeit/reference/make_styles_docx.md).
For draft m01, that is `manuscript/manual/v001_m00_AB.docx`. In this
example, the styles from the coauthor’s edit of draft m01 go into the
next draft, `v001_m02`:

``` r
writeit::make_styles_docx(
  "manuscript/manual/v001_m01_AB.docx",
  "manuscript/built/v001_m02/resources/reference.docx"
)
```

- **What the new file holds:** the styles, the theme and the fonts of
  the coauthor’s file. It also has the style `Note`, in red, and the
  style `Table Note`, for the note below a table.
- **Never pass the coauthor’s file to Pandoc as `reference-doc`.**
  Pandoc copies the last section properties of that file, with any
  tracked layout change. Word then does not open the output, and Pandoc
  reports no error.
- **The page.**
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md)
  and
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  take the paper size and the margins of `reference.docx`. The file of
  [`make_styles_docx()`](https://www.rwhite.no/writeit/reference/make_styles_docx.md)
  gives none, so the page is then A4 with margins of 2.54 cm.

The three functions do these steps:

1.  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
    first deletes the files of an earlier build. It copies each file at
    the top of `results/v001/output/` into the draft, and renders each
    `.qmd` file of `resources/` with Quarto. The `.docx` files go to the
    top of the draft, and the `.md` files stay in `resources/`. It also
    writes the record `resources/rendered.tsv` of what the draft shows.
    Its help page lists the cases in which it stops.
2.  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
    writes the filled-in table of each checklist file of `guidelines/`:
    `resources/checklist_<id>.md`, and `checklist_<id>.docx` at the top
    of the draft. A result item gets the status `numbers found` only
    when each formatted string of each of its blocks occurs in the text.
    A result item whose blocks have only figures gets `no number`, and a
    reader checks it. The column Reported in names the section with the
    caption of the figure or the table, and each section with a result
    of the item. A journal gets the `.docx`, which names no file. The
    `.md` lists the sources, for the project.
3.  [`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md)
    writes the manifest `built.frozen.md5` with the md5 of each file of
    the draft.

**When a draft is old, render it again in the same folder.** When it is
frozen, or a coauthor got it, build the next draft in a new folder, such
as `manuscript/built/v001_m02/`. A frozen draft MUST NOT change.

The rule `draft_current` compares the record `resources/rendered.tsv`
with the project. It fails when a value, an analysis file, a format, the
name of a table, `manuscript/formatters.R` or the code of
`manuscript/blocks.R` changed after the render. A new run of the
analysis with the same values and the same code leaves the draft
current. It also fails when a rendered file, a copied output or a file
that was in `resources/` at the render changed. A new number of a figure
alone does not fail this rule. Put each R script and each part that a
`.qmd` reads in `resources/`. The rule fails a file that reads code from
outside that folder with
[`source()`](https://rdrr.io/r/base/source.html),
[`sys.source()`](https://rdrr.io/r/base/sys.source.html),
[`knitr::read_chunk()`](https://rdrr.io/pkg/knitr/man/read_chunk.html),
`child` or `{{< include >}}`.

**To give a figure or a table a new number,** change the number in its
name in `manuscript/blocks.R`, such as `tab_1_weekly` to `tab_2_weekly`.
Run
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
correct the names, the captions and the pointers in the `.qmd` files,
and render. The analysis does not run again. An old
`word_table("tab_1_weekly")` or an old image path stops the render. A
block can also move in the list `blocks`.

After a FAIL, run
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
and then
[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md).
When
[`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
wrote a new file and no render followed, the copies in the draft differ
from the output folder, and the rule `built_outputs_current` fails.

[`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md),
[`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
and
[`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md)
stop on a frozen draft. The rule `frozen_versions_unchanged` of
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
fails when a file of a frozen draft changed.

## Check the draft

Run these checks in this order. Fix each finding before the next check.

1.  **[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md).**
    It runs the rules of the rule set that `writeit.yml` names. The
    handover rules check the results file and the blocks, and that the
    values of the blocks come from both as they are now. The manuscript
    rules check that nothing in the newest draft is older than its
    numbers. They also check the drafts, their text, the checklist files
    and the figure code. Under `writeit_2026_12_22`, the manuscript
    rules include the text rules `no_em_dash`, `no_list_lines` and
    `no_internal_names`, and the rule `cross_references_found`. The
    general rules of checkit check the code under `R/` and in
    `manuscript/`, the file names and the frozen manifests.
    `manuscript/blocks.R` can have any number of lines. The reference
    page of
    [`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
    lists each writeit rule. In a session that is not interactive, it
    quits R with status 1 after a FAIL.

    **The pages.** The rule `word_pages` converts each Word file of the
    draft with LibreOffice. It fails a split number of a table, a word
    outside the margins and a blank page. It also fails a table or a
    figure on the page of the one that it directly follows. It needs
    `soffice` of LibreOffice, and `pdftotext`, `pdffonts` and `pdftoppm`
    of poppler-utils, on the `PATH`. Without them, or when one of them
    fails, it gives SKIP, so nobody read the pages. When the computer
    does not have the font of a table or of the text, a fault that can
    come from the other font is a WARN of `word_pages_font`.

2.  **The check script of the project, on the `.qmd` files and the
    rendered `.md` files.**
    [`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
    checks none of the three points below, so the project MUST have its
    own script for them.

3.  **The sections and the word count.** The rule `document_sections` of
    [`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
    checks both. “The sections and their limits” below shows it. When
    the journal counts in another way, count by script.

4.  **The text notes, with
    [`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md)
    on the rendered `.md`.** It lists each line with an unfinished
    marker, a word that often marks mannered prose, a corrective
    contrast or a reader instruction.

5.  **The walk of the journal rubric.** Mark each criterion of the
    rubric as met, not met, or out of scope with the reason.

6.  **An independent review by a second AI model,** against the rubric,
    in at most two rounds.

7.  **The read of each display alone.** A reader gets 20 seconds for one
    display, without the text. The reader names the population, the
    denominator, the comparison, the outcome, the time point, the units,
    the main result and its uncertainty. Revise the display when one is
    missing.

8.  **The prose read by a fresh reader,** last but one. It covers the
    manuscript, the SAP, the supplement, the captions and the table
    notes.

9.  **The cross-reference sweep, with
    [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
    and the rule `cross_references_found`,** last.

### The sections and their limits

Give the headings of each document and their word limits in
`writeit.yml`. `manuscript` is the name of the file `manuscript.qmd`:

``` yaml
extends: writeit_2026_12_22
rules:
  document_sections:
    documents:
      manuscript:
        total: 5000
        sections:
          Abstract: {max: 250}
          Methods:
            max: 1000
            sections:
              Study population:
              Statistical analysis: {max: 400}
      sap:
        sections:
          Study design:
```

A heading without a limit MUST be there, with text.
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
fails a section that is missing, twice there, without text, out of order
or too long. It prints the count of each named section, also when the
rule passes. A section that is not in the list is allowed. `total` is
the limit of the sum of the first sections of the list, here Abstract
and Methods. So the list decides what it covers: name the keywords and
the declarations only when they count. No heading counts, so an abstract
of 250 words below its heading passes `max: 250`. The reference page of
[`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
tells which words count.

### The order of the displays and of their names

The rule `display_numbering` fails a file whose captions of one series
are out of order, such as Table S1, S3, S2 in the supplement. It also
fails a workbook or a sheet with the name `nonum_`.

Give the names that each table has in one order, such as the groups of a
comparison, in `writeit.yml`:

``` yaml
extends: writeit_2026_12_22
rules:
  display_names:
    names:
      groups: [Unexposed, Exposed before, Exposed during]
```

[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
then fails a sheet of `tables.xlsx` whose headers or first column have
these names in another order. When a name has more columns, such as
“Exposed: n” and “Exposed: %”, they stand next to each other. The rule
does not find two columns of values that changed places below correct
headers. The reference page of
[`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
tells how a cell matches a name.

### The check script of the project

The check script of step 2 finds these three problems:

- **In the `.qmd`:** a typed result or a typed constant of a package.
  The rendered `.md` does not show whether a number was typed.
- **In the `.md`:** the wrong order of the primary measure in the
  abstract and in the conclusions.
- **In the `.md`:** an effect claim that breaks the significance wording
  of the fixed rules.

Before you trust a pass from the script, show that it fails on a broken
copy. Copy the `.qmd` and the rendered `.md`, and add the violation of
each check to the file that it reads. Compare the md5 of each copy
before and after, to show that the copy changed. Then the script MUST
fail on the copies and pass on the real files.

The rule `methods_no_results` fails a result in the Methods. A result is
a value of a block that is an interval with a decimal, a p-value, a
number with three or more significant digits, or a number with a number
in brackets. A whole number below 1,000 and a whole number from 1900 to
2100 without a separator do not count. So the Methods MAY name an arm, a
number of weeks, an age band such as 18-64 or a threshold such as 5%.

The rules `no_em_dash`, `no_list_lines` and `no_internal_names` read the
rendered `.md` files of the newest draft. When the newest draft is a
coauthor `.docx`, each of them gives SKIP.

A note of
[`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md)
is a candidate for the prose read of step 8, never a finding. For
example, a scientific question in the Introduction is a note of the kind
`reader instruction`, and it stays. For a submitted version,
[`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md)
MUST give no row of the kind `unfinished marker`.

Add a regular expression for each internal label of the study to the
parameter `extra` of `no_internal_names` in `writeit.yml`. A section
where the journal asks for a list, such as “Key points”, MAY hold list
lines. Put its level-1 or level-2 heading in the parameter `lists_under`
of `no_list_lines`:

``` yaml
extends: writeit_2026_12_22
rules:
  no_internal_names:
    extra: ['\bNP[0-9]{2}\b']
  no_list_lines:
    lists_under: [Key points]
```

In step 6, verify each finding against the code or its source before you
act on it, also a finding of a person. Report which findings you
rejected, and why. Reject one that only asks for more detail or more
caveats, by the proportion rule.

**Fix a sentence only when it misleads a reader on something that
matters, or contradicts another part of the paper.** Do not turn the
Methods into the algorithm: that detail belongs in the documentation of
the package. When generated text has a defect, correct the package and
the document at the same time.

**After an edit in step 6 or later, the writer renders the draft again
and runs steps 1 to 5 again.** The writer also reads each changed claim
against its estimate, because a sentence can turn a finding around and
keep the right numbers.

The prose read of step 8 comes after steps 5 to 7, because their fixes
add sentences. Mannered prose is most common in those new sentences. The
section “Prose patterns” tells how to read.

The cross-reference sweep of step 9 comes last, because each earlier
edit can renumber a display or move a sentence.
[`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
lists each pointer of the rendered `.md` files to a table, a figure or a
supplementary item, beside the title of the item. Give
[`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
the main text and the supplement together, because a pointer can point
to the other file. Then run
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
again. Its rule `cross_references_found` fails on each pointer to an
item with no caption or heading. A main-text “Table N”, “Figure N” or
“Fig. N” needs no caption.

From the second draft on, the rule `pointers_kept` compares each pointer
with the same sentence of the draft before. It fails a pointer that
names another display now, unless a title occurs twice or a display has
no title. The help of
[`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
lists what it does not compare. When a display only has a new title, the
PASS line names the pointer.

A pointer that was wrong in the first draft still passes, and so does
one in a new sentence. So read each line, and ask whether the item holds
what the sentence says.

Keep the changelog in `CHANGELOG.md`. Each entry gives the finding, the
edit and the evidence. The entry of a draft also has one line on the
prose read: who read which files, the number of flags and the number
applied. No rule checks this line:

``` text
Prose read: a second model read manuscript.md, sap.md and manuscript_si.md. 14 flags, 11 applied.
```

## Deliver the draft

- **Commit the draft folder.** Then `git diff --no-index` between the
  rendered `.md` of two drafts shows which numbers changed.
- **Check the `.docx` before you send it.** Unzip it and check that each
  `.xml` and `.rels` part parses.
- **Look at the pages in Word.** The rule `word_pages` reads them in
  LibreOffice. Word can break a line or a page at another place. A table
  with more than 7 columns gets `landscape = TRUE`.
- **While the `.qmd` is the source, make a redline against the
  coauthor’s original** with the Compare function of Word. Our changes
  then show as tracked changes on the text of the coauthor. Never accept
  the tracked changes of the coauthor.
- **Write a short note to the coauthor.** Say which sections changed and
  why, what is theirs to write, and which decisions are open. Send only
  the decisions that they must make.
- **The `.qmd` is the source until the first submission.** After it, the
  `.docx` is the source, and nobody copies the tracked changes of a
  coauthor back into the `.qmd`. Record the date on which the `.qmd`
  stopped being the source.

## Edit a coauthor’s Word file

When the `.docx` is the source, as “Deliver the draft” says, make each
edit as a tracked change with
[`track_edits()`](https://www.rwhite.no/writeit/reference/track_edits.md).
Write the edits and the replies to comments in one YAML file beside the
`.docx`, such as `manuscript/manual/v001_m01_edits.yml`:

``` yaml
- find: a cohort of 100 adults
  replace: a cohort of 120 adults
- find: "very "
  replace: ""
- comment: Is this the final number
  reply: Yes, it is.
```

`find` is text that the document holds once, in one paragraph. `comment`
is the text of a comment, or its start. Then write the new file:

``` r
writeit::track_edits(
  "manuscript/manual/v001_m01_AB.docx",
  edits = "manuscript/manual/v001_m01_edits.yml",
  out = "manuscript/manual/v001_m01_AB2.docx",
  author = "A. Author",
  date = "2027-01-15"
)
```

- **When an item does not fit the document,
  [`track_edits()`](https://www.rwhite.no/writeit/reference/track_edits.md)
  writes nothing.** The message names each item at fault. The help page
  of
  [`track_edits()`](https://www.rwhite.no/writeit/reference/track_edits.md)
  lists each reason. Make an edit that it cannot make, such as one in a
  citation field, in Word.
- **An edit in your own earlier insertion is not tracked.** The inserted
  text itself changes. `author` MUST be the name that the earlier
  insertion has.
- **Run
  [`check_tracked_edits()`](https://www.rwhite.no/writeit/reference/check_tracked_edits.md)
  with the same arguments before you send the file.** It stops on a
  change that the YAML file does not list. Run it before you save the
  file in Word, because Word gives new ids.

## Design notes

This section gives notes for four designs. A project MAY add its own
notes on top, for example for an exposure classifier.

### Observational studies

This applies to a cohort, case-control or cross-sectional study.

- **The analysis script gives the Methods wording:** the cohort, the
  exclusions, the variables, the model, the estimand and the adjustment
  set. Read its configuration, data and analysis sections, and cover
  each one in the Methods.
- **The exclusion log.** When the project keeps one, it gives the flow
  and the counts. Describe the exclusions in the order of the log.
- **Package documentation.** Read the documentation of a package before
  you describe a method that it implements.
- **A design word makes a claim about each later step of the analysis.**
  Before you write “matched”, “stratified”, “weighted” or “censored”,
  check what the analysis does after that step.
- **Matching is a design,** so name the design as it was. The analysis
  MUST account for the matching factors, by conditioning on the sets or
  by adjustment for the factors, and the Methods say which.
- **The numbers come from the results file.** If the analysis writes
  only workbooks, add a
  [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)
  call to the analysis first. Do not parse the workbook.
- **The checklist is STROBE** for the design, with RECORD on top for
  routine registry data.
- **Licences of checklists.** Where the licence of a checklist forbids
  derivatives, use the item ids and short topic labels only.

### Prediction models

This applies to the development or the validation of a prediction model.

- **The Methods wording** comes from the analysis script and the
  documentation of each package that it uses, as for an observational
  study.
- **The calibration plot and the decision curve** follow the written
  guide that the project keeps for these plots. Quote that guide, and do
  not describe these methods from memory.
- **The numbers** come from the results file of the analysis, as for an
  observational study.
- **The checklist is TRIPOD+AI,** item by item.
- **In an external validation, keep the definitions and the equations of
  the original paper as published.** Report how the model performed
  against the original results at the strength that the numbers support.

### Mediation analyses

This applies to an analysis that divides an association into paths. It
adds to the notes for the design of the study.

- **Describe the direct and the indirect routes in plain language.** Say
  which paths overlap: “The path through sleep includes the part that
  also goes through exercise.”
- **Keep a subtotal apart from a further contribution.** Do not count a
  subtotal twice.
- **Do not make a causal claim that the design does not support.**
- **A significant indirect effect is not a significant total effect.**
  Say which of the two a sentence is about.
- **Give each path estimate an arrow of its own** in the figure, and
  show the direct effects apart from the indirect ones.
- **Define the denominator of a share of the total effect.** Put the
  share under its exposure, beside the effects.
- **A share is unstable when the total is near zero.** Consider an
  interval for it.
- **The checklist is AGReMA,** beside that of the design.

### Target trial emulations with swereg

This applies to a target trial emulation analysed with
[swereg](https://papadopoulos-lab.github.io/swereg/).

**The Methods wording comes from the methods articles of swereg,** on
its site. Read them before you write a Methods sentence. Do not describe
a method from the source code or from memory.

- **The articles of swereg** cover the arm assignment, the eligibility,
  the timing, the censoring, the deviations, the terms, the weights and
  the estimator. They also give short past-tense text for the Methods.
- **The specification** of the study gives its eligibility, its
  confounders, its outcomes and its contrasts.
- **Citations of the estimator.** Hernán 2008 and 2016 and Danaei 2013
  give the design and the estimator. Cole and Hernán 2008 give the
  truncation of weights at the 1st and the 99th percentiles. Read each
  paper before you state what it says.
- **Describe a deviation from each layer that defines it.** An exposure
  classifier MAY join treatment periods across short gaps before swereg
  applies its own gap tolerance. Then the project notes MUST name the
  documentation of the classifier.
- **Define ITT and PP** at their first use in the Methods.
- **One target trial emulation project is one manuscript.**

The results file of swereg has its own fields. The documentation of
swereg gives them, and this article does not copy them.

These are the defaults of the paper:

- **Per-protocol (PP) is the primary estimand,** unless the lead author
  chose intention-to-treat (ITT). The other one is secondary and is
  reported.
- **The primary estimand comes first** in each table, in the text and in
  the supplement. The main tables MAY hold it alone, with the other
  estimand in supplementary tables that mirror them.
- **The columns of an estimate table** are the same for each estimand:
  the events, the weighted rate, the risk difference and the incidence
  rate ratio. The results of swereg have an interval for the last two,
  and not for the rate. So a table note says that the rates are weighted
  point estimates.
- **The primary measure is the risk difference at the main horizon.**
  The main horizon is the one in the registered protocol. If the
  protocol names none, ask the lead author. The incidence rate ratio is
  secondary, and fixed rule 6 puts the risk difference on its left.
- **A withheld risk difference** is reported as not estimated, with the
  reason that swereg gives. The minimum-events rule of swereg is the
  only rule that withholds a sparse estimate.
- **Small arms stay in the results table.** The events column shows how
  small they are, so add no footnote of our own that only repeats the
  counts.
- **Each negative control is beside its outcome.** In the text, give the
  two results in consecutive sentences, and interpret the outcome
  through its negative control. A study without a negative control shows
  none, and stage 1 proposes no new analysis.
- **The flow diagram counts a person at a step only when the step
  removes the last person-trial of that person.** Label each step “N
  person-trials (M persons excluded entirely)”.
- **Unknown persons.** If a criterion has no global attrition count, the
  number of distinct persons is unknown. Then give the person-trials
  only.
- **The trials of a negative control have their own eligibility
  criteria.** Do not write “the same eligibility criteria”.
- **Name the contrasts in words.** An enrollment id or a trial id never
  appears.

The supplement holds these items, unless the lead author drops one in
stage 1. The writing guide sets their order and layout.

- The TARGET checklist, generated by swereg and read sentence by
  sentence.
- The RECORD checklist, for routine registry data.
- A flow diagram for each contrast, from the CONSORT diagrams of swereg,
  with each generated label read before use.
- The covariate balance: the baseline table by weighting, and the Love
  plots.
- The tables of the secondary estimand that mirror those of the primary
  one.
- The protocol adherence: the person-trials under ITT and under PP, and
  their percentage, for each arm.
- The feasibility of each horizon: for each contrast and horizon, the
  expected events and whether the estimate was made.
- The sensitivity analyses: untruncated weights, calendar periods,
  secondary horizons, and contrasts too small for the main text.

**The SAP that swereg generates is the base of the SAP.** An older SAP
that a person wrote is only a source of text.

- **Keep an inventory of each paragraph of both SAPs,** with its source
  and a verdict. The verdicts are keep, corrected, removed, add, already
  covered, wrong, out of date and not needed.
- **Check that the final SAP equals the inventory.**
- **Correct the known defects of a generated SAP:** weighted event
  counts in place of observed counts, a wrong package version, and
  internal names. Remove empty `[PI: ...]` sections, and dropped
  outcomes that are listed as analyses.
- **Merge generated paragraphs that say the same** into one plain
  paragraph.
- **The numbers of the comparisons** follow the order of the enrollments
  in the specification.

swereg writes more prose that goes into the paper: the TARGET text and
the CONSORT labels. Read each generated sentence. Do not review the code
that writes it.

## Prose patterns

In step 8 of “Check the draft”, a fresh reader reads each sentence that
we wrote or changed against this section. That covers generated text
too.

The reader is not the writer, because a writer does not see their own
patterns. The reader flags each sentence with its pattern and a plain
rewrite, and edits nothing.

The writer checks each flag and applies the flags that hold. After that,
the writer does what “Check the draft” asks after an edit.

The word list of
[`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md)
finds few of these patterns, because most patterns are sentence shapes.
So a human or model reader MUST read each sentence.

The patterns come from the Wikipedia page [Signs of AI
writing](https://en.wikipedia.org/wiki/Wikipedia:Signs_of_AI_writing)
(CC BY-SA 4.0) and the [humanizer
skill](https://github.com/blader/humanizer) by Siqi Chen (MIT licence).
This section adapts them to scientific writing. Each example sentence
below is invented.

### The plain form

A plain sentence states one fact in literal words, with a real subject
and a real verb. “Is”, “has” and “was” are good verbs. A pointer to a
table is a plain sentence: “Table 3 gives the follow-up time of each
arm.” Technical terms stay. Keep the articles and the verbs.

### Sentence shapes

| Pattern | What it looks like | Plain form |
|----|----|----|
| Corrective contrast | “X, not Y”, “not X but Y”, “not only X” or “Y rather than X”, when nobody claimed Y. “The survey asked about weekdays, not weekends.” | State X and stop: “The survey asked about weekdays.” When the contrast carries a fact, write two sentences. |
| Figurative verb | “acts as a window into”, “paints a picture of”, “the cap trimmed the sample” | The literal verb: “shows”, “describes”, “the cap reduced the sample” |
| Copula avoidance | “constitutes”, “serves as”, “stands as” or “boasts” in place of “is” or “has” | “is”, “has” |
| Appositive afterthought | A second clause after a comma: “Ages are grouped in ten-year bands, a choice the checklist allows.” | Two sentences: “Ages are grouped in ten-year bands. The checklist allows this.” |
| Comparison clause as decoration | “next to Table 2, which gives them by region”; “at a loss of power against the full sample” | “Table 2 gives them by region.”; “It has less power than the full sample.” |
| Superficial -ing clause | A closing “showing…”, “ensuring…”, “pointing to…” or “adding to…” that adds a judgement and no fact | Cut it, or make it a sentence with its own source. |
| Rule of three | Three adjectives or three parallel phrases where the content has one or two | List what there is. |
| Elegant variation | A synonym for the same thing in the next sentence: “participants”, then “respondents”, then “subjects” | One term for each concept, each time. |
| False range | “from X to Y” where X and Y are not on one scale | Name the things. |
| Hidden actor | “It was agreed that…”, “The files are kept…” when the actor matters | Name the actor, or state the fact. |
| Signposting | “Here we set out…”, “It should be stressed that…”, “This section covers…” | Say the thing. |
| Summary line | “To sum up”, “In all”, or a closing sentence that repeats the paragraph | Cut it. |

### Words that often mark the patterns

A word below is a candidate, never an error. Read the sentence before
you flag it.

- **Words of importance:** crucial, pivotal, vital, key as an adjective
  of importance, testament, valuable and enduring.
- **Words of display:** delve, tapestry, landscape in an abstract sense,
  underscore, highlight as a verb and showcase.
- **Words of effort:** intricate, nuanced, multifaceted, meticulous,
  garner, foster, enhance, leverage, seamless and comprehensive.
- **Filler adverbs:** notably, importantly, crucially, essentially,
  indeed, moreover, furthermore, additionally and “in other words”.
- **Significance inflation:** “paves the way for”, “is a testament to”,
  “speaks to wider trends” and “marks a turning point”.
- **Didactic hedges:** “it should be stressed”, “it bears mentioning”,
  “although details are scarce” and “as far as can be told”.
- **Generic conclusions:** “these results have wide implications”, and
  “more research is warranted” without the research that is meant.

### Do not flag

- A statistical or epidemiological term in its technical sense. This
  covers “associated with” for a reported association, “robust” for a
  robust variance estimator and “significant” beside a test result.
- More technical terms: “causal”, “empirical”, “sensitivity analysis”,
  “landmark” and “per-protocol”.
- A contrast that is the content of the sentence, such as the definition
  of a deviation from the protocol.
- A pointer to a display or a section.
- Coauthor prose that stays. Flag it only when it is false or breaks a
  fixed rule.
- Length alone, unless a sentence has more than 25 words.

### Hedges and the strength of claims

Remove hedges such as “might possibly”, “could perhaps” and “one could
argue”. Keep a qualifier that the evidence needs.

### Leftovers from chat and drafts

Remove each sentence addressed to a chat reader, such as “Sure, here is
the revised paragraph” or “Tell me if you want more changes”. Remove
each placeholder that is not an open note, such as “\[Author name\]”,
“20XX-XX-XX” or “www.example.org”.

An open note to a coauthor, such as a red `NOTE:` or `[VERIFY]`, stays
until someone answers it. Do not narrate a change. A manuscript has one
version, so “now”, “revised” and “the earlier rule” describe nothing
that a reader saw. Write what the method does.

### Citations

A reference that a model generated can have these four faults. Check
each new reference once:

- The DOI resolves, and it resolves to the cited paper.
- The cited paper says what the sentence says. Read it, by the fixed
  rule that each factual sentence has a source.
- No URL holds a tracking parameter, such as `utm_source=`.
- The text cites each reference of the list.

### Formatting

The writing guide of the journal sets the case of the headings. Some
journals use title case, and many use sentence case. Running text has no
bold type outside the run-in labels of a journal. The main text has no
list and no emoji. Source files use straight quotation marks.

## Prompts for the two stages

Use these prompts with an AI model that can read files. Replace each
part in angle brackets. A project README MAY give a copy with its own
paths.

The two stages are separate on purpose. If you skip stage 1, the model
decides the layout as it drafts. The lead author then corrects each
choice of order and presentation.

Stage 1, overview and display plan:

``` text
Follow stage 1 only of the writeit article "Writing a manuscript":
https://www.rwhite.no/writeit/articles/writing-a-manuscript.html
Do not write any manuscript text.

Design: <observational study, prediction model, mediation analysis, or target trial emulation with swereg>
Project notes: <path, or "none">
Journal writing guide: <path to the writing guide of the journal, current version>
Reporting checklist: <path to the checklist file in guidelines/>
Specification: <path to the specification>
Results file: results/<version>/results.qs2, written by writeit::write_results()
Existing manuscript: <path to the .docx of the coauthor, or "none">

Read the inputs in the order that the article gives. Quote them; do not paraphrase them.
Before you ask me anything, read the closed issues, the emails and the decision files of the project.

Then give the four parts of the report to the lead author: the results overview,
the story in three sentences, the display plan for the main text and the supplement
within the cap of the journal, and the open judgement calls as self-contained questions.

When I approve, write manuscript/display.md as the article says, and stop.
```

Stage 2, write:

``` text
Follow stage 2 of the writeit article "Writing a manuscript":
https://www.rwhite.no/writeit/articles/writing-a-manuscript.html
Write the draft <manuscript/built/vNNN_mKK> from the approved manuscript/display.md.

Design: <observational study, prediction model, mediation analysis, or target trial emulation with swereg>
Project notes: <path, or "none">
Journal writing guide: <path to the writing guide of the journal, current version>
Results file: results/<version>/results.qs2
Blocks: manuscript/blocks.R, with the project formatters in manuscript/formatters.R, made with writeit::make_blocks() into results/<version>/blocks.qs2
Figures and tables of the blocks: writeit::draw_blocks() into results/<version>/output
Existing manuscript: <path to the .docx of the coauthor, or "none">

Change manuscript/display.md only with my approval. If an item cannot work, stop and ask.
Write the Methods from the sources that the design notes and the project notes name.
They say what was done, so do not hedge. Put the details in the SAP; there is no supplementary methods section.
Give each result with writeit::txt() on a block. Never type a result. Compute a constant of a package
in the .qmd, from the package that made the data.
Edit the text of the coauthor minimally, and list each changed sentence, before and after.

Build the draft as the article says, in this order: writeit::draw_blocks(),
writeit::render_built(), writeit::make_checklists(), writeit::check_all().
Run the nine checks of the article in order, with the prose read last but one
and the cross-reference sweep last. Then run writeit::freeze_built(). A fix after the freeze goes into the next draft.
Then deliver as the article says, with the note to the coauthor.
```

## Audit mode

Use audit mode when the text of a manuscript exists and nobody built it
from a results file.

1.  Check five things. Write each result to its own note under `audit/`:
    - **Numbers:** one line for each number, against the results file at
      the printed precision, with a verdict and the field that holds it.
      Record an arguable claim, and do not call it wrong.
    - **Design:** the Methods text, against the sources of the design
      notes.
    - **Journal and checklist:** the submission limits of the writing
      guide and the checklist, item by item, with what is missing.
    - **Claims:** each sentence that the data or a cited source does not
      support, and each break of a fixed rule.
    - **Prose:** each sentence that matches a pattern of the section
      “Prose patterns”, from a read of the whole text by a fresh reader.
2.  Apply only the changes that a finding supports. Do not reword a
    correct sentence, cut a sentence that carries a positive point or
    add self-critical framing. After the changes, read each changed
    claim against its estimate, and each changed section against the
    rubric of the journal.
3.  Make the next draft, with an entry in `CHANGELOG.md` (finding, edit,
    evidence) and a redline. Ask the lead author before each judgement
    call.

## The stack

writeit is one package of a stack. A stack is a set of packages that
each do one part of the work from the data to the paper. The package
[pbn](https://www.rwhite.no/pbn/) gives an analysis project its layout
and checks it. It runs the real data and simulated data with known
expected values as one plan. The package
[swereg](https://papadopoulos-lab.github.io/swereg/) prepares Swedish
registry data and analyses target trial emulations. From the results
file of an analysis, writeit builds the paper.
