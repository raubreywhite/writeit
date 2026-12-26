# Writing a manuscript

## Introduction

This article tells a person or an AI agent how to write a manuscript
from an analysis with the functions of writeit. It applies to each
journal that has a writing guide. It holds the fixed rules, the two
stages, the prompts and the audit mode. The table gives the article and
the section for each task:

| For this task | Article | Read this section |
|----|----|----|
| Start a new paper | [Writing a manuscript](https://www.rwhite.no/writeit/articles/writing-a-manuscript.md) | “Stage 1: overview and display plan” |
| Start a new paper. The notes add what is specific to a design. | [Design notes](https://www.rwhite.no/writeit/articles/design-notes.md) | “Design notes” |
| Set up the files, the blocks and the figures, or put a number into a `.qmd` file | [Set up the files of a manuscript](https://www.rwhite.no/writeit/articles/set-up-the-files.md) | “The layout of a project”, “One whole manuscript file” |
| Write or edit any text | [Writing a manuscript](https://www.rwhite.no/writeit/articles/writing-a-manuscript.md) | “The fixed rules” |
| Write or edit any text, or do the prose read of a draft | [Prose patterns](https://www.rwhite.no/writeit/articles/prose-patterns.md) | “Prose patterns” |
| Write the Methods or the SAP, the statistical analysis plan | [Methods, results and displays](https://www.rwhite.no/writeit/articles/methods-results-and-displays.md) | “Methods and SAP” |
| Write the Methods or the SAP, with what is specific to the design | [Design notes](https://www.rwhite.no/writeit/articles/design-notes.md) | “Design notes” |
| Write the Results or the supplement | [Methods, results and displays](https://www.rwhite.no/writeit/articles/methods-results-and-displays.md) | “Results”, “The supplement” |
| Make a table, a figure, a caption or a note, and choose what it holds | [Methods, results and displays](https://www.rwhite.no/writeit/articles/methods-results-and-displays.md) | “Displays” |
| Make a table, a figure, a caption or a note, and put it into a `.qmd` file | [Set up the files of a manuscript](https://www.rwhite.no/writeit/articles/set-up-the-files.md) | “Tables”, “The layout of a project” |
| Render, check and freeze a draft | [Build and check a draft](https://www.rwhite.no/writeit/articles/build-and-check-a-draft.md) | “Build a draft”, “Check the draft” |
| Send a draft, edit a coauthor’s file, answer a comment | [Working with coauthors](https://www.rwhite.no/writeit/articles/working-with-coauthors.md) | “Deliver the draft”, “Working with coauthors” |
| Check a paper that nobody built from a results file | [Writing a manuscript](https://www.rwhite.no/writeit/articles/writing-a-manuscript.md) | “Audit mode” |
| Give the work to an AI model | [Writing a manuscript](https://www.rwhite.no/writeit/articles/writing-a-manuscript.md) | “Prompts for the two stages” |

A manuscript is built from one results file. Every result in the text
comes from a block, which reads the results file. Nobody types a result.
The one exception is a constant of a package, such as the length of a
time window. The `.qmd` computes it from the package that made the data.
Every requirement comes from the journal’s writing guide and the
reporting checklist.

The work has two stages, with a stop between them. Stage 1 decides what
the paper shows. Stage 2 writes it, with [“Stage 2:
write”](#stage-2-write), [Methods, results and
displays](https://www.rwhite.no/writeit/articles/methods-results-and-displays.md),
[Build and check a
draft](https://www.rwhite.no/writeit/articles/build-and-check-a-draft.md)
and [Working with
coauthors](https://www.rwhite.no/writeit/articles/working-with-coauthors.md).
Do not write manuscript prose in stage 1.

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
- **Caveats.** Leave out a limitation, a caveat or a sensitivity
  analysis that would not change how a reader sees the result. A tiny
  finding of a check is repaired or dropped, and does not become a
  sentence of the paper.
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
  supplement and generated table text. The section [“Prose
  patterns”](https://www.rwhite.no/writeit/articles/prose-patterns.html#prose-patterns)
  lists the shapes to remove.
- **Ask the lead author before each judgement call:** the primary
  estimand, the contrasts to show, an arguable coauthor sentence, and
  whether to add a limitation. First read the closed issues, the emails
  and the decision files of the project, and ask only what is open.
  Restate a large request before you start.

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

3.  **The design notes** of the section [“Design
    notes”](https://www.rwhite.no/writeit/articles/design-notes.html#design-notes),
    and the notes of the project when it has its own.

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
| Coauthor text exists, usually in the Introduction and the Discussion | Edit minimally. |
| No text exists, and the content is the lead author’s, such as the literature or the clinical implications | Write a plan. |
| Methods and Results | Write them in full. |
| Abstract, title, keywords and lay summary | Write them to the limits of the writing guide. Carry the checklist items that belong there. |

- **Coauthor text exists, usually in the Introduction and the
  Discussion.** Edit minimally. Change a sentence only when the results
  make it false or it breaks a fixed rule. Keep the rest verbatim, with
  its citations, and also each text that is published already. List each
  changed sentence, before and after.
- **No text exists, and the content is the lead author’s, such as the
  literature or the clinical implications.** Write a plan from the
  writing guide: one bullet for each paragraph, with what it does and
  the checklist items it carries. Mark the plan for the lead author. Do
  not invent literature.
- **Methods and Results.** Write them in full. The Methods and the SAP
  follow the sources of the [design
  notes](https://www.rwhite.no/writeit/articles/design-notes.html#design-notes)
  and the checklist, item by item. The Results and the supplement follow
  `manuscript/display.md`, item by item. The sections [“Methods and
  SAP”](https://www.rwhite.no/writeit/articles/methods-results-and-displays.html#methods-and-sap),
  [“Results”](https://www.rwhite.no/writeit/articles/methods-results-and-displays.html#results),
  [“The
  supplement”](https://www.rwhite.no/writeit/articles/methods-results-and-displays.html#the-supplement)
  and
  [“Displays”](https://www.rwhite.no/writeit/articles/methods-results-and-displays.html#displays)
  give the rules. Each result is a
  [`txt()`](https://www.rwhite.no/writeit/reference/txt.md) call.

## Prompts for the two stages

Use these prompts with an AI model that can read files. Replace each
part in angle brackets. A project README MAY give a copy with its own
paths.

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
Read each part that the table in its introduction names, too.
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
Then deliver as the article says, with the note to the coauthors.
```

## Audit mode

Use audit mode when the text of a manuscript exists and nobody built it
from a results file.

1.  Check five things. Write each result to its own note under `audit/`:
    - **Numbers:** one line for each number, against the results file at
      the printed precision, with a verdict and the field that holds it.
      Record an arguable claim, and do not call it wrong.
    - **Design:** the Methods text, against the sources of the [design
      notes](https://www.rwhite.no/writeit/articles/design-notes.html#design-notes).
    - **Journal and checklist:** the submission limits of the writing
      guide and the checklist, item by item, with what is missing.
    - **Claims:** each sentence that the data or a cited source does not
      support, and each break of a fixed rule.
    - **Prose:** each sentence that matches a pattern of the section
      [“Prose
      patterns”](https://www.rwhite.no/writeit/articles/prose-patterns.html#prose-patterns),
      from a read of the whole text by a fresh reader.
2.  Apply only the changes that a finding supports. Do not reword a
    correct sentence, cut a sentence that carries a positive point or
    add self-critical framing. After the changes, read each changed
    claim against its estimate, and each changed section against the
    rubric of the journal.
3.  Make the next draft, with an entry in `CHANGELOG.md` (finding, edit,
    evidence) and a redline. Ask the lead author before each judgement
    call.

## The stack

The package [pbn](https://www.rwhite.no/pbn/) gives an analysis project
its layout and checks it. The package
[swereg](https://papadopoulos-lab.github.io/swereg/) prepares Swedish
registry data and analyses target trial emulations. From the results
file of an analysis, writeit builds the paper.
