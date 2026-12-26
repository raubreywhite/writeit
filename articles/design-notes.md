# Design notes

This article is for the writer of the Methods of one study. Read the
notes for its design, beside [Writing a
manuscript](https://www.rwhite.no/writeit/articles/writing-a-manuscript.md).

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
  and not for the rate.
- **The primary measure is the risk difference at the main horizon.**
  The main horizon is the one in the registered protocol. If the
  protocol names none, ask the lead author. The incidence rate ratio is
  secondary, and [fixed rule
  6](https://www.rwhite.no/writeit/articles/writing-a-manuscript.html#the-fixed-rules)
  puts the risk difference on its left.
- **A withheld risk difference** is reported as not estimated, with the
  reason that swereg gives. The minimum-events rule of swereg is the
  only rule that withholds a sparse estimate.
- **Small arms stay in the results table,** without a footnote of our
  own. The events column shows how small they are.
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
