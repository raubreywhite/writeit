# Changelog

## writeit 2027.1.12

- The article “Prose patterns” has the pattern “Self-criticism”. The
  writing skill has the same rule, also for study documents: state a
  choice and its reason, and keep limitations in their own section.

## writeit 2027.1.11

- When a block loads a package,
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  keeps the options that were added during the block. It removed the
  options of data.table, and the second block that used data.table
  stopped with an error.

## writeit 2027.1.10

- [`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md)
  gives a note of the kind `"clipped sentence"` for a label with a colon
  that stands for a sentence, such as “Censoring: first excess week.”
- The tutorial skill asks for whole sentences under a word limit. It has
  a checklist for study documents that a package generates.
- The checks of a method or evidence reference ask for failed
  predictions, the new place of each moved condition and the current
  names of sheets and files.

## writeit 2027.1.9

- Clarified which examples belong with a rule and added checks for moved
  claims, generated prose and rendered math.
- Distinguished reference tasks from teaching and added checks for the
  evidence behind scientific claims.
- Added video checks for spoken names, diagram selections and legibility
  on phones.
- Added guidance on building a diagram in layers and checking its
  alignment, countdown and playback.
- Required reviewers to explain a changed example and verify the
  expected result for runnable examples.
- Added checks for definitions, command context, data corrections and
  direct interaction with figures.
- Added an independent prose review to the teaching checklist and
  removed the requirement to ask a question for each concept.
- Made teaching material from the tutorial pipeline exclusive to pkgdown
  and added package archive checks.
- Left playback to the viewer and added checks for playback instructions
  and timed exercise waits.
- Added guidance on D3 for interactive articles and on timing the
  narration to the action in a video.
- Added a skill for planning the mix, coverage and reading order of
  articles and lessons.
- Grouped related functions in one worked example and added checks for
  when a task needs a separate article.
- Added review checks for concepts, coding tutorials, worked examples
  and how-to guides.
- Added separate reviews of the reasoning and the rendered lesson,
  followed by checks of affected sections.
- Updated the teaching skills to show the problem each new idea solves
  before introducing it.
- Added writing skills for tutorials, slides and narration to the source
  repository.
- The installed package no longer has the articles as a file, so
  `system.file("docs", package = "writeit")` finds nothing. The website
  has each article as Markdown, such as
  <https://www.rwhite.no/writeit/articles/writing-a-manuscript.md>.
- The first table of “Writing a manuscript” gives the article and the
  section for each task.

## writeit 2027.1.8

- The article “Writing a manuscript” is now seven articles, each with
  one topic. It keeps the fixed rules, the two stages, the prompts and
  the audit mode, and its first table links to the other six: “Set up
  the files of a manuscript”, “Methods, results and displays”, “Build
  and check a draft”, “Design notes”, “Prose patterns” and “Working with
  coauthors”.
- The installed file `writing-a-manuscript.md` is still one file, with
  the same rules under the same headings.

## writeit 2027.1.7

- New rule `display_text_length` in the set `writeit_2026_12_22`, at
  `warn`. The caption and the note of a table have at most 80 words
  together, and the legend of a figure at most 100.
- The article “Writing a manuscript” asks for less text in captions,
  notes and legends, and for fewer caveats.
- The article has the new section “Working with coauthors”: questions,
  agreed text, tracked changes and replies to comments.
- The installed package has the article as Markdown, for an AI agent
  without a network:
  `system.file("docs", "writing-a-manuscript.md", package = "writeit")`.
  A table at its top tells which section to read for a task.
- The rules on captions see the caption of an image with a hidden text,
  `fig-alt`. Before, they missed that figure.

## writeit 2027.1.6

- New
  [`track_edits()`](https://www.rwhite.no/writeit/reference/track_edits.md)
  writes a copy of a coauthor’s `.docx` file with the edits of a YAML
  file as tracked changes. It also writes the replies of that file to
  comments. The author and the date are arguments. The earlier tracked
  changes and comments stay. It writes nothing when one item does not
  fit the document.
- New
  [`check_tracked_edits()`](https://www.rwhite.no/writeit/reference/check_tracked_edits.md)
  compares that copy with the coauthor’s file and the YAML file. It
  stops on each other change, and on an id that is there twice.

## writeit 2027.1.5

- `word_pages` starts LibreOffice and poppler-utils without the
  `LD_LIBRARY_PATH` of R. Before, the LibreOffice of an Ubuntu package
  ended with the status 127, and both rules on the pages gave SKIP.
- When a program fails, the SKIP of `word_pages` and `word_pages_font`
  has the first line of its error output.
- A sign of a formula no longer counts as the page number. With
  LibreOffice 26.2, a correct paragraph with a formula failed
  `word_pages` for it.
- A damaged Word file gives its FAIL without a warning of the XML
  reader.

## writeit 2027.1.4

- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  starts a new page before a table or a figure that directly follows
  another one. A page break or a section break that is there already is
  enough. Paragraphs with only white space between the two go, because
  one of them could give a blank page. Several images with one caption
  are one figure.
- The note of a table stays on the page of its last row, and an image
  stays on the page of its caption. Before, a note could go to the next
  page.
- New rule `word_pages`, in the set `writeit_2026_12_22`. It reads the
  pages of each Word file of the newest draft in LibreOffice. It fails a
  split number of a table, a word outside the margins and a blank page.
  It also fails a table or a figure on the page of the one that it
  directly follows. Without LibreOffice or poppler-utils, or when a
  program does not read each page, it gives SKIP.
- New rule `word_pages_font`, at the level `warn`. It has the findings
  of `word_pages` that can come from the font which LibreOffice took for
  a missing one.
- A draft of an older version with two displays on one page now fails
  `word_pages`. Render it again with
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md),
  in a new folder when it is frozen.
- The article “Writing a manuscript” has four new sections: “Methods and
  SAP”, “Results”, “The supplement” and “Displays”. It also has design
  notes on mediation analyses.
- The article no longer asks for supplementary methods. The software
  citations go in the statistical analysis plan (SAP), which is a
  document of its own.
- “Check the draft” in the article has nine steps. The new step 7 is the
  read of each display alone, in 20 seconds. The prose read is step 8,
  and the entry of the draft in `CHANGELOG.md` records its outcome in
  one line.
- [`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md)
  gives the new kind `reader instruction`, such as a question outside
  quotation marks, “Reading the results” or “See the file”. A note stays
  a candidate for a reader, and no rule fails on it.
- `no_list_lines` passes a list in `sap.md`, the statistical analysis
  plan, as it does in a supplement `*_si.md`. A project needs no
  parameter for it.
- `pointers_kept` compares a pointer to a figure and to a table that
  have the same title. Before, it left both out, as it does for a title
  that two figures or two tables of one draft have.

## writeit 2027.1.3

- `display_numbering`, in the set `writeit_2026_12_22`, fails captions
  of one series that are out of order in a file, such as Table S1, S4,
  S3. Before, it read the order of the citations only.
- `display_numbering` fails a workbook and a sheet whose name starts
  with `nonum_`, because it belongs to no display. A text file and an
  image MAY have such a name. Move the workbook out of the output
  folder.
- New rule `display_names`. `writeit.yml` lists sets of names in their
  order, such as the groups of a comparison. The rule fails a header or
  a row of `tables.xlsx` that is out of that order. Without a list it
  finds nothing.
- New rule `pointers_kept`. It fails a pointer, such as “Table S2”, that
  names another display than in the same sentence of the draft before.
  With one draft it gives SKIP.
- [`block()`](https://www.rwhite.no/writeit/reference/block.md) gets the
  argument `parts`.
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  then stops when the counts of an exhaustive category do not add up to
  their total. It also stops on an absent part and on a masked or
  missing count.
- [`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md)
  takes a name after the number, such as `tab_1_weekly`, and `tab_1`
  stops. So after two tables swap their numbers, an old
  `word_table("tab_1_weekly")` stops too, and does not show the other
  table. Give each table a name in `blocks.R` and in the `.qmd` files.
  Then run
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  and
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md);
  the values stay.
- [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  stops when two tables have one number.
- A block can move in the list `blocks`, and its values stay current.
  Before, each reader stopped, and a project with imported values could
  not make them again. A new, a removed and a renamed block still need
  new values.
- `draft_current` fails a file of `resources/` that reads code from
  outside that folder, such as `source("../../../../R/helper.R")`,
  because no record shows a change of it. Move the file into
  `resources/`.
- [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
  and `cross_references_found` read the last item of “Tables S1, S2, and
  S3”. For a pointer “Fig. 1”,
  [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
  gives the title of the caption “Figure 1”, and the other way round.

## writeit 2027.1.2

- `document_sections` no longer counts the words of a heading, neither
  for the section and its subsections nor for `total`. An abstract of
  exactly 250 words now passes `max: 250`. Before, its heading made
  it 251. The text of a footnote on a heading still counts.
- The help of
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md)
  and the article say how to write an interval that no line breaks: with
  `to`, and with the minus sign − for a negative number.

## writeit 2027.1.1

- New rule `document_sections`, in the set `writeit_2026_12_22`.
  `writeit.yml` lists the sections of each document, such as
  `manuscript`. The rule checks that each one is there, once, in order,
  with text and within its word limit.
  [`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
  prints the count of each named section. Without a list it finds
  nothing, so no project has to change.
- In a render,
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md)
  puts an HTML comment around the caption and the note in the Markdown
  copy of a table. So `document_sections` does not count them. The note
  of a table in an older draft counts as text until
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  runs again.
- [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  names a file such as `manuscript_si.qmd` `supplement:` in the Word
  file. Before, it wrote `manuscript_si:`, the name of a file.
- When a render finds no image `../fig_1_curve.png` and the folder has
  `../fake_data_fig_1_curve.png`, the message of
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  names that file. The same holds the other way round.
- [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md)
  keeps an estimate and its interval on one line also after a label, as
  in `HR 1.21 (1.05 to 1.40)`. The label can go on the line above.
- The example `manuscript.qmd` has the headings that a new pbn project
  asks for: Abstract, Introduction, Methods, Results and Discussion,
  with their subsections.
- The help of
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  and the article say that a typed `fig-alt` needs Quarto 1.11.7 or
  newer. An older one leaves the text out of the Word file, and the
  figure then has its caption. The package itself did not change for
  this.

## writeit 2026.12.31

- [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  and `methods_no_results` find a cell with the text `&amp;`, `&lt;` or
  `&gt;` also with Pandoc before 3.9.0.2. Before, a checklist gave
  `numbers missing` for it.

## writeit 2026.12.30

- New
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md)
  writes a finished Word table, with groups of rows, header cells over
  several columns, a note and widths that fill the page.
  `word_table("tab_1", ...)` takes the table of a block. Another format
  than `.docx` gets a Markdown table of the same cells.
- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  stops on each table of a draft that does not come from
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md),
  such as a Markdown table or
  [`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html). Write
  such a table with
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md).
- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  gives each section without a page size the paper of `reference.docx`,
  and else A4. Before, Word chose the paper. It also removes the empty
  page of Quarto between two landscape parts.
- The Word file of
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  has the table of
  [`word_table()`](https://www.rwhite.no/writeit/reference/word_table.md),
  and `<br>` in an item gives a new line there.
- [`make_styles_docx()`](https://www.rwhite.no/writeit/reference/make_styles_docx.md)
  gives the style `Table` no borders, and adds the style `Table Note`.
  Before, the style drew a grid.
- [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  and `methods_no_results` compare the visible text. Before, they did
  not find the cells `A|B`, `93^a^` and `H~2~O` of a table. An `NA` cell
  of a formatted table now counts as empty. Before, it gave
  `numbers missing: NA`.
- The record of a draft now covers the names of the tables of the
  blocks. So `draft_current` fails each draft of an older version whose
  blocks declare a table: build it again with
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md).
- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  gives `manuscript.docx` double line spacing and line numbers. Each
  other file of a draft gets single spacing and no line numbers,
  whatever `reference.docx` has.
- The example file is now `manuscript.qmd`. Before, it was `paper.qmd`.
  Its first chunk holds the two paths once, in the function `number()`.
- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  gives `resources/reference.docx` to Quarto by itself. Before, a header
  without `reference-doc` lost the styles without a message. It stops
  when a header names another reference document or an absent one.
- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  gives each section the header and the footer of `reference.docx`.
  Before, the pages up to the last landscape part had no page number.
- Each page of each Word file of a draft and of a checklist has its
  number in the footer, unless `reference.docx` has a page number
  already.
- The workbooks of
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  have a bold header that stays in view, and columns of 8 to 60
  characters. `drawings_current` fails each older workbook: run
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  again.
- `methods_no_results` and
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  take an estimate with a unit for a result, such as
  `12.3 years (95% CI 10.1 to 14.5)`. A footnote mark, as in `93.4^a^`,
  no longer hides a result.
- [`make_styles_docx()`](https://www.rwhite.no/writeit/reference/make_styles_docx.md)
  puts the text size of the style `Table` where the schema of Word wants
  it. Make an older `reference.docx` again.
- The Word file of a checklist names no file and no folder. A heading of
  a second file has the stem of the file in front, such as
  `supplement: Methods`.
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  stops when `reported_in` or `not_applicable` holds the name of a file
  of the draft.
- The hidden texts of each Word file of a draft and of a checklist hold
  no word of a comment or of a tracked deletion, and no path that Quarto
  or Word wrote. In a file with a comment or a tracked change, the
  alternative text of each figure is its caption. In each other file a
  `fig-alt` stays, and a figure without one gets its caption. The title
  in the properties is the visible title, and the keys of the header are
  gone.

## writeit 2026.12.29

- `no_em_dash`, `no_list_lines`, `no_internal_names` and
  [`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md)
  read an image whose caption or tag goes over lines as one image.
  Before, `no_internal_names` failed the name of its file. They now read
  the text after an image on its line, and an image that does not close.
  Before, they left out each line that starts with `![`.
- [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md),
  `display_numbering` and
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  read the same captions. A label without a title, such as
  “Supplementary Table 5.”, is no caption. New for `display_numbering`
  are headings, such as `## Supplementary Fig. 2. Rate`,
  `**Fig. 2 | Title.**` and an image with a width. New for
  [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
  are “Table S1: Title”, a plain caption without a full stop at its end,
  and an image with a width.
- `results_current` and
  [`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md)
  compare only the source files of `source_md5`. Before, a recorded md5
  of a data file, which is outside the project, gave SKIP. The package
  that reads the data files compares them.
- The messages of
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  give the header `format: {docx: default, gfm: {wrap: none}}`.
- The column Reported in of
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  names each section with a result of the item, or with the caption of
  its figure or table. Before, a short label such as “a” named each
  section. A string that is no result, such as the count “37”, now names
  none.
- The article “Writing a manuscript” shows one whole `.qmd` file, which
  `system.file("example", "paper.qmd", package = "writeit")` gives. It
  asks for `gfm: {wrap: none}`, and tells how to mark a checklist item
  as `not_applicable`.

## writeit 2026.12.28

- New
  [`get_guideline()`](https://www.rwhite.no/writeit/reference/get_guideline.md)
  lists the reporting checklists of
  <https://www.rwhite.no/guidelines.html>. `get_guideline("strobe")`
  checks one and writes it to `guidelines/strobe.yml`. No other function
  of writeit uses the network.

## writeit 2026.12.27

- `display_numbering`, `cross_references_found` and
  [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
  find a caption that is bold or has “Supplementary” or “Supplemental”
  in front, such as `**Supplementary Table S1.** Title.`.
- For `cross_references_found` and
  [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md),
  an old-style caption is the first line of its paragraph and has a
  title. “Supplementary Figure 2” in full points to the supplementary
  figure. Before, it counted as Figure 2, which needs no caption.
- `cross_references_found` fails a list after “Supplementary” in which
  one number has an S and another has none, such as “Supplementary
  Figures 1 and S2”, and a range such as “Figures 1-S2”.
- `display_numbering` reads “Figures 1 and S2” as Figure 1 and Figure
  S2. Before, it read S2 as Figure 2.
- Each rule on the text of a manuscript,
  [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md),
  [`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md)
  and
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  leave out Word comments and tracked deletions. Pandoc writes them into
  the `.md` as spans. Before, a table that only a comment named counted
  as cited.
- `methods_no_results` and `limitations_heading` find a section whose
  heading has a number, such as “2. Methods” and “4 Discussion”.
- `methods_no_results` passes a software version with a hyphen, such as
  `1.1-35.5` and `2.1-0`. An interval with a dash needs a decimal in
  both numbers. With a hyphen without spaces, it also needs a sign, a
  percent sign, a bracket or a label.

## writeit 2026.12.26

- `display_numbering` no longer reads the counts of a title page, such
  as “Tables 2 (limit 3); figures 4 (limit 4)”, as citations. A citation
  in small letters, such as “figure 1”, now counts only inside a bracket
  or after a capital qualifier, as in “Supplementary table 2”.

## writeit 2026.12.25

- `methods_no_results` fails only an interval with a decimal, a p-value,
  a number with three or more significant digits, or a number with a
  number in brackets. Before, it also failed labels and thresholds, such
  as `10th percentile`, `18-64`, `5%` and `0.04`. It now misses an
  interval of whole numbers.

- With `blocks_only: true`, the SKIP of `results_contract` and
  `results_current` says that the results file is on another computer.
  It also says that the stamp of the blocks file is what was checked.

- A new run of the analysis with the same values and the same code
  leaves a draft current. The record of
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  now holds a digest of the block values, their code and `source_md5`,
  and no md5 of `blocks.qs2`. So the element `blocks` of
  [`read_rendered()`](https://www.rwhite.no/writeit/reference/read_rendered.md)
  is now `numbers`. A draft with the old record fails: build it again
  with
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md).

- `methods_no_results` and
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  find a number only as a whole number of the text. Before, they found
  `5%` in `95%`, `1.23` in `11.234` and `123.4` in `1 123.4`.

- [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  gives each PNG and PDF a white background, also with
  [`ggplot2::theme_void()`](https://ggplot2.tidyverse.org/reference/ggtheme.html).
  Before, such a PNG was transparent. It draws each earlier figure
  again.

- [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  writes `NaN` as an empty cell, and `Inf` and `-Inf` as text. Before,
  Excel showed `#NUM!`. It writes each earlier workbook again.

- `drawings_current` fails a `tables.xlsx` or a
  `data_behind_figures.xlsx` of the output folder that no block has,
  also with the prefix `fake_data_`. Before, an old workbook passed when
  the record of
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  was lost.

- A label such as `CCL5 (RANTES)` in a raw value is no formatted number,
  because its digit follows a letter without a space. Before,
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  stopped on it.

## writeit 2026.12.24

- New
  [`read_rendered()`](https://www.rwhite.no/writeit/reference/read_rendered.md)
  gives the record that
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  writes into a draft, with the path of its blocks file. pbn finds the
  scenario of a draft with it. A field that is absent, cut off, empty or
  of another form is `NA`.
- `draft_current` and `real_values_used` fail a draft whose record has
  such a field, and `draft_is_real` warns. Before, a damaged path of the
  values passed `real_values_used`.
- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  stops when `blocks_values` is an absolute path or does not end with
  `.qs2`.

## writeit 2026.12.23

- New
  [`external()`](https://www.rwhite.no/writeit/reference/external.md)
  declares a figure or a table that a person made, as `figure` or
  `table` of a
  [`block()`](https://www.rwhite.no/writeit/reference/block.md).
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  writes its note as `<name>_external.txt`, and copies its image. A
  block with only an
  [`external()`](https://www.rwhite.no/writeit/reference/external.md)
  needs no `fn`, and then it has no value.
- A figure MAY be a gtable or another grob. The device of a PDF is now
  [`grDevices::cairo_pdf()`](https://rdrr.io/r/grDevices/cairo.html),
  which embeds the fonts and draws characters such as U+2212. On a
  computer that cannot open it,
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  stops. Before,
  [`grDevices::pdf()`](https://rdrr.io/r/grDevices/pdf.html) replaced
  such characters. The digest of a PDF names the device, so each earlier
  PDF is old, and
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  draws it again.
- [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  puts `fake_data_` before the name of each figure and workbook of fake
  values. Each rule and
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  know these names. The parameter `name_prefix` of `display_numbering`
  is gone.
- The rule set `writeit_2026_12_22` has 4 new rules. `drawings_current`
  is the part of `draft_current` on the figures and the tables, and runs
  without a draft. It also fails a file `fig_*` or `tab_*` of the output
  folder that no block has. `draft_current` gives SKIP without a draft,
  and lost the parameters `versions`, `version_pattern` and `output`.
- `image_paths` fails an image of the newest draft that is not a file at
  the top of the draft. Before, a copy of an old figure in `resources/`
  passed.
- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  records the path of `blocks_values` and whether its values are fake.
  The new rule `real_values_used` fails a draft with fake values when
  real values of its version exist. The new rule `draft_is_real` warns
  on a draft with fake values. `built_reads_own_version` now reads the
  text of the sources and no call: each piece of text that holds `.qs2`
  MUST be the whole path of the recorded file, in a file at the top of
  `resources/`. Its parameter `calls` is gone. `draft_current` fails a
  draft with an older record: render it again.
- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  stops when Pandoc does not find an image. Before, the Word file had no
  image, and no message told it.
- The general rules that read code, and the rules on the figure code,
  now read `manuscript/*.R` too. `loc_per_file` leaves out
  `manuscript/blocks.R`, with the new parameter `except` of checkit
  2026.12.22. `blocks_list` does not count a file of `manuscript/` as
  other code when `others` is empty.
- `lower_case_names` passes a Word file of `manuscript/manual/` with a
  name that `draft_names` asks for. Before, it failed
  `v001_m01_AB.docx`, so no name passed both rules.
- `methods_no_results` ignores a value without a digit, a whole number
  below 1,000 and a year from 1900 to 2100. Before, it failed the name
  of an arm and the number of a week.
- [`txt()`](https://www.rwhite.no/writeit/reference/txt.md) and the
  other readers keep `blocks.R`, `formatters.R` and the blocks file in
  memory, each with the md5 of its bytes. A changed file is read again.
- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  leaves out a folder whose name ends with `.qmd`. Before, it took it
  for a source.
- A definition of `blocks.R` is drawing code when its name starts with
  `draw_`, in any case. Each other definition is value code, and the
  digest `code_md5` covers all value code. A new theme in `draw_theme()`
  makes the figures and the tables old, and no number. Before, each
  change made each number old.
- [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
  each reader and `blocks_list` stop or fail when value code names a
  `draw_` definition. They also do when the `fn` of a
  [`figure()`](https://www.rwhite.no/writeit/reference/figure.md) is a
  name without `draw_`.
- [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  and
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  compare the files of `source_md5` with the manifest, and stop when one
  changed. They then run each file of functions and constants. New
  argument `home` is the folder of the project. With `run_all = TRUE`,
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  also runs a file that assigns the value of any call. The argument
  `envir` is gone. Before, a change of `CFG` made no number old.
- [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  and
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  stop when [`attach()`](https://rdrr.io/r/base/attach.html) put a list,
  a data.frame or a file on the search path.
- The stamp has the new elements `results_file`, `source_md5`, `run_all`
  and `manifest_extra`, and `results_md5` MAY be `NULL`. A blocks file
  with the old stamp stops: write it again with
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md).
  [`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md)
  takes the new arguments `path` and `run_all`.
- [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md),
  [`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md),
  `check_blocks` and `methods_no_results` find the results file through
  the stamp. Before, they took `results.qs2` beside the blocks file.
- `results_current` with `blocks_only: true` fails when a source file of
  the project is not that of the stamp. Before, nothing compared them.
- `blocks.R` and `formatters.R` MAY assign a constant at the top level.
- The digest of a figure or a table also covers `formatters.R`, the
  constants of `blocks.R` and `source_md5`.
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  draws each figure again once after this update.
- A figure can call the functions of `formatters.R`. An error names the
  figure and the block also when it comes from ggplot2 during the draw.
- A block with a figure MAY return a named list of data.frames. Each one
  is a sheet `<figure>.<element>` of `data_behind_figures.xlsx`.
- `blocks_list` and the readers give the right line and no path for a
  file that R cannot parse, also when its path is long.

## writeit 2026.12.22

- [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  takes the path of the results file in place of the results object. It
  stamps the values with the md5 of that file and a digest of the code
  of the blocks. The stamp also holds the version, scenario, sim and
  fake mark of the manifest.
- [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md),
  [`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  and the rule `check_blocks` stop or fail when the results file or the
  code of the blocks changed after
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md).
  Before, a block changed by a factor of 100 passed.
- [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md)
  takes `blocks_file`, and each reader takes `results_file` and
  `blocks_only`. A blocks file without the stamp stops: write it again
  with
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md).
- [`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)
  takes the stamp as its third argument. New
  [`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md)
  makes it, for a project that carries its values through another file.
- New [`figure()`](https://www.rwhite.no/writeit/reference/figure.md)
  and
  [`table_sheet()`](https://www.rwhite.no/writeit/reference/table_sheet.md)
  declare the figure and the table of a block, and
  [`block()`](https://www.rwhite.no/writeit/reference/block.md) takes
  `figure`, `digits` and `table`. New
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  writes their files and removes its files with an old number. It stops
  on a file that something else wrote or changed. New
  [`bin_counts()`](https://www.rwhite.no/writeit/reference/bin_counts.md)
  counts the values of each bin.
- The rule set `writeit_2026_12_22` replaces `writeit_2026_12_03` and
  `writeit_2026_12_04`. It holds each parameter of each rule, so
  `writeit.yml` can set `blocks_only: true`.
- `check_blocks` also checks the values of the version of the newest
  draft.
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
  each reader and `blocks_list` accept one shape of the blocks file
  only: functions, each name once, and one `blocks <- list(...)`.
  [`?blocks_stamp`](https://www.rwhite.no/writeit/reference/blocks_stamp.md)
  gives it.
- Removed: `writeit_messages()` and the arguments `messages`,
  `block_class`, `require_block`, `block_call` and `fake_attribute`. A
  block MUST be a call
  [`writeit::block()`](https://www.rwhite.no/writeit/reference/block.md).
- writeit now imports openxlsx.
- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  and the rules read a wildcard in the name of the project folder, such
  as `study[1]`, as plain text. Before, `copy_outputs()` could delete a
  file in a folder with a similar name.
- `results_contract`, `results_current` and `blocks_list` now give FAIL
  when a values file `blocks.qs2` or a draft folder needs the absent
  results file or `blocks.R`. Before, they gave SKIP, and `blocks_list`
  gave PASS when a results label was there. `blocks_list` gives SKIP
  when nothing needs the absent `blocks.R`.
- `results_contract` and `results_current` now check the results of the
  newest label, of the newest version with a values file and of the
  newest draft. Before, they read the newest label only. `check_blocks`
  reads the newest values file, also when a newer results folder is
  empty. It gives SKIP when the version of the newest draft has no
  values file.
- `blocks_list`, `methods_no_results` and `display_numbering` now also
  read the files of the version of the draft. `display_numbering`
  matches the manuscript with the outputs of its own version. Before, it
  used the outputs of the newest label.
- `built_outputs_current` now gives FAIL for a draft whose output folder
  is absent. `built_layout`, `built_outputs_current` and
  `built_reads_own_version` give SKIP in place of PASS when the newest
  label has no draft folder.
- `guidelines_valid` and `guidelines_covered` now give SKIP when there
  is no checklist file, and `draft_names` when there is no draft folder
  and no Word file. `guidelines_covered` also gives SKIP in place of
  PASS when `blocks.R` is absent.
- `limitations_heading`, `methods_no_results` and `display_numbering`
  now give FAIL when the newest draft folder has no manuscript file. The
  first two also fail a manuscript in which no file has the section
  `heading`. Before, the three rules gave PASS, or `methods_no_results`
  gave SKIP without block values.
- `display_numbering` now gives FAIL when a values file, a draft or a
  manuscript file needs an absent output folder. `methods_no_results`
  gives FAIL when a values file or a draft needs an absent `blocks.R`.
  The three rules give SKIP when there is nothing to check.
- New rule `draft_current` fails the newest draft, a figure or a table
  that is older than the values or the code of its blocks.
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  takes `blocks_file` and `blocks_values`, and writes the record
  `resources/rendered.tsv`. A draft without this record fails: render it
  again.
- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  takes `output`, and copies the output files into the draft before it
  renders. `copy_outputs()` is not exported any more. Before, a render
  that came before the copy left an old figure in the Word file, and
  [`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
  passed.
- [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  stops when a `.qmd` file gives no `.docx` or no `.md`, and on a
  `reference.qmd`. Put `format: {docx: default, gfm: default}` in the
  header. It also stops when a file of `resources/` changes during the
  render, as an extra format makes it do. It deletes the files of an
  earlier render before it checks anything else, and it renders without
  the cache of knitr. `draft_current` fails a draft when a file of
  `resources/`, a rendered file or a copied output changed after the
  render.
- [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  writes a file again only when the value, the code or the formatter of
  its block changed, or when the file is absent. Its record has two new
  columns. It stops on the old record: delete that and the files that it
  names.
- Project formatters have one form: functions in `formatters.R`.
  [`txt()`](https://www.rwhite.no/writeit/reference/txt.md),
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  and
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  take its path as `formatters_file`, by default beside `blocks_file`.
  The argument `formatters` is gone, and so is `envir` of
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md).
- `format` is optional for a block with a `figure` and no `table`.
  [`txt()`](https://www.rwhite.no/writeit/reference/txt.md) stops on
  such a block, and
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  gives its items the new status `no number`.
- `blocks_list` and the readers take one string in `items`, and stop or
  fail on `items = c()`. The arguments of
  [`figure()`](https://www.rwhite.no/writeit/reference/figure.md) in
  `blocks.R` MUST be constants, except `fn`. `fn` is `function(...)` or
  a function of `blocks.R`.
- `blocks_list` takes the names of project formatters from
  `formatters.R` only. A variable `ci` in an analysis script passes. It
  also fails a `formatters.R` that does not parse or that assigns a name
  twice.
- `results_contract` fails a manifest whose version is not the label of
  the folder, also `NA`.
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  takes a results file with the version `NA`.
- The digest of the code of the blocks is the same on each platform and
  with each line end. A number of a function counts as its text in
  `blocks.R`. Before, a constant near the largest number of R gave
  another digest on a Mac with an Arm processor.
- The rules give each path without a slash at its start on Windows too.
  Before, a finding there named `/manuscript/built/v001_m01`.
- [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  finds the rendered `.md` file in a folder whose path has a backslash,
  starts with `~` or ends with a slash. Before, it stopped, on Windows
  also with the path of
  [`tempfile()`](https://rdrr.io/r/base/tempfile.html). No function or
  rule reads a lock file `~$*` of Word, Excel or PowerPoint, and
  [`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md)
  leaves it out. A number outside a function of `blocks.R`, such as
  `width = 0.747863`, has one digest on each platform. If
  `draft_current` fails for a figure size such as `7.2`, call
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  and render again.
- [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  stops on a `blocks.R` of another shape also when no item asks for a
  result.
- [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)
  creates the folder of its path.
- `results_contract` and `results_current` take the parameter
  `blocks_only`, `false` by default. With `true`, an absent results file
  gives a SKIP that names it.
- [`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md)
  now gives FAIL in place of SKIP for a result without a manifest, in
  `element_names`, `manifest_data`, `manifest_source` and
  `results_current`. Write such a result again with
  [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md).

## writeit 2026.12.7

- The article “Writing a manuscript” and the README name the rule set
  `writeit_2026_12_04`. The article names the four new rules of that set
  where it describes the checks. It names
  [`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md),
  [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
  and
  [`make_styles_docx()`](https://www.rwhite.no/writeit/reference/make_styles_docx.md)
  where it describes the checks, the pointer sweep and `reference.docx`.
- New
  [`make_styles_docx()`](https://www.rwhite.no/writeit/reference/make_styles_docx.md)
  writes a Pandoc `reference.docx` with the styles, theme and fonts of a
  coauthor’s `.docx` file. It adds the Pandoc styles that the file
  lacks, 9 pt tables with full cell borders and the red character style
  `Note`.
- The rule set `writeit_2026_12_04` adds the rule
  `cross_references_found`, which fails a pointer such as “Table S3” or
  “Fig. 4” to an item with no caption or heading. New
  [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
  lists each pointer of `.md` files beside the title of its item.
- New rule set `writeit_2026_12_04` adds the rules `no_em_dash`,
  `no_list_lines` and `no_internal_names`, which check the `.md` files
  of the newest draft. New
  [`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md)
  lists the unfinished markers, the mannered words and the corrective
  contrasts of `.md` files for a human read.
- With a draft and no finding, the PASS lines of `built_layout`,
  `built_outputs_current` and `built_reads_own_version` now name the
  newest draft folder, such as `manuscript/built/v001_m01`. Before, they
  printed the template `manuscript/built/{version}`. No status changes.

## writeit 2026.12.6

- New article “Writing a manuscript” on the site, on how to write a
  manuscript from an analysis with writeit.
- The rules `built_layout`, `built_outputs_current` and
  `built_reads_own_version` now give SKIP with “there is no draft” when
  no draft folder matches, in place of PASS. The status of a project
  with a draft does not change.

## writeit 2026.12.5

- The error of
  [`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md)
  for a bad checklist file now names the help page
  [`?read_guidelines`](https://www.rwhite.no/writeit/reference/read_guidelines.md).

## writeit 2026.12.4

- New
  [`plot_dag()`](https://www.rwhite.no/writeit/reference/plot_dag.md),
  [`plot_path_model()`](https://www.rwhite.no/writeit/reference/plot_path_model.md)
  and
  [`panel_numbers()`](https://www.rwhite.no/writeit/reference/panel_numbers.md)
  draw a causal diagram, a fitted path diagram and a table of numbers
  under a figure. On the inputs of the tests of pbn 2026.12.20, they
  give the layer data and the errors that pbn gives.
- New
  [`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md)
  reads the checklist files `guidelines/*.yml` of a project. The
  argument `keys` names the item keys that an entry MAY have beyond the
  base schema.
- The error of
  [`block()`](https://www.rwhite.no/writeit/reference/block.md) for a
  bad item now gives the example `"guide:1a"` in place of
  `"strobe:13a"`.
- New `copy_outputs()`,
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  and
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  build a draft folder. On the inputs of the tests of pbn 2026.12.20,
  they write the files that pbn writes.
- New
  [`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md)
  writes a manifest of each file of a complete draft with
  [`checkit::freeze()`](https://www.rwhite.no/checkit/reference/freeze.html).
  After it,
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md),
  [`make_checklists()`](https://www.rwhite.no/writeit/reference/make_checklists.md)
  and
  [`freeze_built()`](https://www.rwhite.no/writeit/reference/freeze_built.md)
  stop on that draft.
- `writeit_messages()` gives 2 more texts: `make_checklists` and
  `render_built`.
- checkit moves from Suggests to Imports, at version 2026.12.4 or later.
- New internal rules `built_layout`, `built_outputs_current`,
  `built_reads_own_version` and `draft_names` check the newest draft
  folder and the names of the drafts. `writeit_messages()` gives 1 more
  text: `copy_outputs`.
- New internal rules `display_numbering`, `no_plot_title`,
  `no_plot_subtitle` and `no_plot_caption` check the numbers of the
  figures and tables and the figure code. On the inputs of the tests of
  pbn 2026.12.20, they give the findings that pbn gives.
- New internal rules `methods_no_results` and `limitations_heading`
  check the text of the newest draft. The Methods section holds no
  formatted block value, and the Discussion section has a heading on the
  limitations.
- New internal rules `results_contract`, `results_current`,
  `blocks_list` and `check_blocks` check the results files, the blocks
  file and the values of the blocks of the newest label. A missing
  results file or values file gives SKIP. `writeit_messages()` gives 2
  more texts: `source_md5_out` and `block_needed`.
- New
  [`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
  gives the 16 rules of writeit as a checkit registry. New
  [`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
  and
  [`check_manuscript()`](https://www.rwhite.no/writeit/reference/check_manuscript.md)
  run them with the 12 general rules of checkit, in one call of
  [`checkit::check_folder()`](https://www.rwhite.no/checkit/reference/check_folder.html).
  The rule set `writeit_2026_12_03` gives each rule its level and
  parameters. `writeit_messages()` gives 4 more texts: `check_all`,
  `check_help`, `guidelines_help` and `rules_help`.
- The rule `blocks_list` takes the parameter `others`, the globs of the
  other code files. It never counts the run script `script` among them,
  so each use there gives one finding.

## writeit 2026.12.3

- First version: the package frame.
- New
  [`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md)
  checks a results object on 6 rules and gives PASS, FAIL or SKIP for
  each. New `writeit_messages()` gives the texts that name a function in
  a finding.
- New
  [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)
  adds a manifest to a results object and writes it with qs2. It writes
  no file when
  [`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md)
  gives a FAIL.
- New [`block()`](https://www.rwhite.no/writeit/reference/block.md),
  [`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
  [`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)
  and
  [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md)
  declare and check the blocks, write their raw values to a blocks file,
  and read that file.
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  writes no file when a block fails.
- New [`txt()`](https://www.rwhite.no/writeit/reference/txt.md) formats
  the raw value of a block with a project formatter or a house
  formatter, and returns one cell as a string. New
  [`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md)
  gives the 5 house formatters `ci`, `p`, `effect`, `n_pct` and
  `mean_sd`.
