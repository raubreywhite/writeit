# Methods, results and displays

This article is for the writer of the Methods, the statistical analysis
plan, the Results, the supplement and the displays. [Writing a
manuscript](https://www.rwhite.no/writeit/articles/writing-a-manuscript.md)
gives the rules for all text.

## Methods and SAP

A paper has three parts: the main Methods, a statistical analysis plan
(SAP) and the supplementary results. **There is no supplementary methods
section.** The SAP is a document of its own, such as `sap.qmd` in
`resources/`. It holds each detail that the main Methods leave out.

In the sections “Methods and SAP”, “Results”, “The supplement” and
“Displays”, a rule without SHOULD or MAY is a MUST.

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
- **A caption points to the SAP** and never explains a method.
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
  it.
- **A note has only what a reader needs to read the display:** units,
  the adjustment, abbreviations, and what would mislead without it.
- **A note does not say** what the software does, what the Methods say,
  that all is well or that a small number is small.
- **Length.** The caption and the note of a table have at most 80 words
  together, and the legend of a figure at most 100. The rule
  `display_text_length` gives a WARN above this.
- **A caption says which population a count describes** when the display
  does not show it, such as eligible before the comparators were drawn,
  or enrolled.
- **Say what each colour represents.** Keep a positive screen apart from
  a diagnosis.
- **Abbreviations.** Define one at its first use in each document, and
  only when the document uses it again. In a caption, define only one
  that is not common in the field.
- **Captions are in the `.qmd`,** never in the saved figure. A figure
  has no title inside the plot.
- **Each display has one caption.** The text cites each display, for the
  first time in the order of the numbers, without a gap.
- **Add no symbol or note to a table that weakens the estimates of the
  study.** An asterisk reads as statistical significance.
- **Give the interval of each estimate that has one in the results.**
- **Say in a note when the weights are extreme or an estimate is
  unstable.**

### Names, order and colours

- **The name of a group MUST be unambiguous.** “Both sports” can mean
  two groups or one group that plays both, so write “football and
  swimming”.
- **Define a short name** at its first use in the Methods, in captions
  like an abbreviation and at the top of the supplement. The abstract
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
  for each follow-up. A wide table MAY be split by follow-up.
- **The parts of a subtotal add up to it** before they are rounded.
- **Categories that exclude each other** SHOULD be one 100% bar for each
  group, with its denominator and all percentages.
- **Name the base of a percentage.** A percentage of all persons differs
  from a percentage of those with a positive screen.
- **The primary figure SHOULD stay focused.** Secondary plots MAY go to
  the supplement.
- **Ratio axes.** A ratio axis is on the log2 scale, with symmetric
  breaks (0.5, 0.71, 1, 1.41, 2) and no zero.
- **Look at each saved figure** before you finish the draft.
