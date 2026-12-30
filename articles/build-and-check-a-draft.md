# Build and check a draft

This article is for the person or the AI agent that turns the `.qmd`
files into a checked draft. [Set up the files of a
manuscript](https://www.rwhite.no/writeit/articles/set-up-the-files.md)
describes these files. The next step is [to deliver the
draft](https://www.rwhite.no/writeit/articles/working-with-coauthors.md).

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
    It runs the rules of the rule set that `writeit.yml` names. They
    check the results file, the blocks, the drafts and their text, the
    checklist files and the code. The reference page of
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
    contrast, a reader instruction or a clipped sentence.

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
  of [the fixed
  rules](https://www.rwhite.no/writeit/articles/writing-a-manuscript.html#the-fixed-rules).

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
caveats, by the [proportion
rule](https://www.rwhite.no/writeit/articles/writing-a-manuscript.html#the-fixed-rules).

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
section [“Prose
patterns”](https://www.rwhite.no/writeit/articles/prose-patterns.html#prose-patterns)
tells how to read.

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
