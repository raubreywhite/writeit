---
name: tutorial-writing
description: Draft or review concepts, coding tutorials, worked examples and how-to guides in vignettes, pkgdown articles, slides and spoken scripts. Use before writing examples or approving a lesson. Include method and evidence sections in mixed articles, and study documents that a package generates.
---

# Write a tutorial

State the task or the problem in terms the reader already knows. Explain the idea before showing syntax.

## Decide whether to add an article

Use article-planning when deciding the mix or order of a collection, if available. Start with the task a reader wants to complete. Find the closest existing article and example. A new public function triggers a coverage review. It does not justify a new article on its own.

- Use the function reference for the signature, defaults, return value and argument details.
- If the reasoning stays the same, teach one representative function. Explain when to choose each variant and what changes.
- Give each supported variant a short runnable call in the article. Check its result against the expected output. List it under the main example in the function index.
- If the assumptions, interpretation or failure modes change, explain the new decision. Add a section if the existing example still works.
- Create a separate article only for a task readers would seek independently. Explain why adding a section would interrupt the existing task.

For example, a plan can read a report specification from a list or a data frame. Show how to choose the input format in one article. Compare the results for the same specification.

Check the package inventory against the articles. Classify example and test helpers from their documentation tags. Keep deprecated calls in the migration guide. Report any supported function without a checked example. Apply the same decisions when planning videos.

## Choose the purpose

Ask what the reader needs to do next. Identify each task the section serves. The presence of code tells you little about that choice.

- A **method reference** lets readers look up a setting or check how a method computes a result.
- An **evidence reference** lets readers verify a claim against the results under the stated conditions.
- A **concept** helps the reader explain or predict something. Show why correcting a count changes the data while choosing another region changes the argset.
- A **coding tutorial** teaches a skill through practice. Guide the reader through building a plan. Let them change a count and check both totals.
- A **worked example** explains a decision through a complete solution. Show why the reporting request determines which combinations of place and week to include.
- A **how-to guide** helps an experienced reader complete a task. Show how to choose workers for their system and verify the result against a sequential run.

Keep a lookup example with the rule if it states who qualifies or whether a boundary value counts. A method reference MAY include a calculation needed to interpret the rule, even in the installed package.

Apply the teaching checks and pkgdown rules only to teaching sections, including a worked example inside a reference. If readers need the installed reference, link from it to the worked example on pkgdown.

A worked example can stand alone or appear inside another section. A case study can connect several decisions. Carry the same assumptions and outputs from one decision to the next.

[Diátaxis](https://diataxis.fr/how-to-guides/) distinguishes getting a job done from learning a skill. A guide can assume the stated prerequisites.

## Give each abstraction a purpose

Every abstraction MUST solve a problem the learner has already experienced in the example.

A familiar example can show the problem directly. Explain when the simple approach works and where it fails. Use the same example to check the proposed solution.

A report lists ten visits for Monday. The clinic recorded six on Monday and four on Tuesday. The script counted both days.

The discrepancy explains why the calculation needs attention. A separate problem, such as a missing region, explains why the analyst needs a list of analyses.

Use this test while planning. The article need not repeat a sequence of questions, mistakes and corrections for each term.

Read every entry page and video on its own. A reader can arrive through a search result or an embedded player. Define a term with a concrete example before using it to explain another term.

For example, counting visits for children is one analysis. Counting visits for adults is another. Both use the same function. The argument set for children contains `age = "0-17"`. The one for adults contains `age = "18+"`.

Before a command, say what the reader already has, what is missing and what the result will tell them. A direct call can check a calculation before the plan runs it. Matching totals alone cannot establish that two calls used identical inputs.

## Test what the reader can do

Choose a variation that changes a decision. Supply the facts a reader needs to reason through it. Work out the answer before running the example. Explain which assumption makes a plausible alternative fail.

A clinic labels visits “child” or “adult”. The report sums the counts for each label. A total for all ages needs both groups. Selecting “everyone” would match no records. In R, summing the empty selection gives a misleading zero.

Use the variation where the distinction matters. A diagram, a comparison in prose or a checked example can teach it. Avoid adding a standard exercise to every section.

## Choose the example

Use the smallest example that still shows why the choice matters. Give the reader enough information to predict the result. Use the same names and values in the explanation, diagram, example and output.

Use the workflow a practitioner would repeat. For a correction, identify the record by its fields, such as day and age group. Correct the source, rebuild any objects that retain the old values and rerun the analysis. An example about reproducing a published report may need a saved extract.

When debugging, inspect the function the reader runs. Show the command that reveals the intermediate values. A second implementation can hide the original error.

For example, a clinic recorded eight visits by children on Monday and twelve on Tuesday. How many visits did children make? The counts give twenty visits. A child could visit twice, so the counts cannot tell us how many children came.

## Choose a visual for the decision

Prefer a table, figure or interactive example when it helps the reader compare, trace or predict. In an exercise, give the evidence before the answer.

- Use a table for exact comparisons. Put the observed and expected values beside each other. Label the units and period.
- Use a plot for a pattern or trend. Use a diagram to show how an input reaches the result.
- Prefer interactive [D3](https://d3js.org/) when changing an input lets the reader test a prediction. Show the same states and reasoning without JavaScript.
- Keep a short sentence when it answers the question more clearly. Omit decorative figures.

For a worked example, state the discrepancy and show its cause. For an exercise, let readers find it in the table.

For example, let readers change the number of workers and see which tasks run together. Label illustrative schedules. Distinguish the order of completion from the order of the results.

Use the same inputs and verified results in the article, slides and video. Let the video play straight through. The viewer decides when to pause or practise. Show each change as the narrator describes it. Keep optional interaction in the article. Show the before and after states with a short explanation wherever the learner cannot operate the controls.

### Build a diagram in layers

When the reader needs to understand a system, start with the problem in familiar terms. Show the general structure before filling in the example. Use one diagram throughout. Keep shared parts in place so the reader can follow a change.

For example, a table of totals can show that two groups differ. It cannot show why both calculations receive the same records. Build up the explanation in the figure.

1. Draw the boundary of the plan, its source of data, the analyses inside it and their results.
2. Open each analysis. Show the data and the argument set entering the action function separately.
3. Add the clinic table and the age labels to the same drawing. Keep each role visible beside its value.
4. Trace each call to its result. Explain why changing the age selects different records.

Use only the layers that teach a relationship. A static figure can suffice. For an animated article, use D3 where it helps readers follow a change. Start when the figure comes into view. The explanation MUST finish without a click. Offer pause, replay and direct access to each layer. Show the complete figure and explanation with reduced motion or without JavaScript.

If a figure advances automatically, readers MUST see the time until the next step. Show the seconds alone, such as “5s”, beside a progress bar. Give the timer an accessible name. Use the same clock for the countdown and the transition. Pause both when the reader pauses, scrolls away or hides the tab. Resume with the remaining time. Hide the timer when no change is scheduled.

Every event needed to explain the result MUST happen automatically. If a new region exposes a copying error, show its arrival, the error and the correction. Leave the controls available for readers to test other cases. Keep the figure in place when readers need to compare states.

Give each step a title that identifies the operation, quantity or discrepancy on screen. For example, “East and West include Tuesday” tells the reader which reports to check. Avoid slogans and invented motives. Reserve the explanation for the caption.

Use motion to explain what changed. For example, bring separate scripts together as they become one function. Keep the data sources in place. A light shadow can distinguish a control from a label. Make the control recognisable without the shadow.

## Edit the words

Apply these rules to headings, diagram labels, captions and speech as well as paragraphs.

- Name the actor and the action. Replace “The selection process is performed” with “The function selects visits by age group.”
- Keep facts that affect interpretation. Name the group, unit, period and comparison where a reader could mistake them.
- Remove promises, slogans, metaphors, stock transitions and praise. Delete a closing summary if it repeats the result.
- Ask a question when the reader can use the evidence to make a choice. Cut questions that introduce the next sentence.
- Use the same term for the same thing. Define a technical term when the reader first needs it.
- Keep instructions within 20 words and descriptions within 25 words per sentence. Split at the change of thought.
- Keep a qualification that changes the claim. Remove a hedge only after checking the evidence.
- State a choice and its reason, then stop. Do not criticise your own work, apologise for a choice or argue with a critic who is not there. A limitation stands once, in the section for limitations.
- Write whole sentences in paragraphs and captions. To meet a word limit, cut a topic or move it to its own article. Never drop the subject or the verb. Replace “Censoring: first excess week.” with “A woman is censored in the first week beyond the tolerance.”

## Write a pkgdown article

This pipeline MUST publish teaching material only on pkgdown. Put the article, scripts and figures under `vignettes/articles/`. Exclude that directory in `.Rbuildignore`. Keep teaching dependencies in `Config/Needs/website` when only the site needs them.

Omit the vignette engine and index entries. Keep function help and runnable reference examples in the package. When moving a vignette, retain its published URL and replace calls to `vignette()` with article links.

When readers need to decide whether to use a package, the introduction SHOULD be conceptual and code-free. A small package for one familiar task MAY open with a practical guide.

In a conceptual introduction, explain what the package does early. Show the problem in a familiar example and explain when a simpler approach suffices. Define each term through its role in that example. Link to the first runnable example. Keep setup instructions and function lists on the practical pages.

Give the learning goal a clear label in a compact overview table. Name the practical outcome. Avoid instructions to understand, decide or predict when the goal can name the task directly. Align the table and prose with the title. Put code output directly below its code.

State when to use the method and what the example assumes. Put each explanation next to the code it explains. Show the relevant output and explain how to recognise a wrong result. Keep runnable code, links and warnings intact during a prose edit.

For example, replace “We will now explore the output” with “The second entry contains 33 adult visits.” Explain why it is second if the reader relies on order.

## Review checklist

Use a fresh copy for each lesson or article. Record the version and the page, cue or output that supports each tick. Explain any item that does not apply. Leave unverified items open.

Complete both passes and the independent prose review before paid narration or publication. The sources below inform the checks. The review schedule and any local duration or word limits are editorial decisions.

### Evidence of learning

For each teaching article or lesson, the reviewer MUST record the following evidence before approval. Keep the record in the review. Word count and function coverage cannot establish understanding.

- [ ] Identify a decision in a changed example. Cite the passage or figure that supplies the reasoning.
- [ ] Devise a fresh variation and predict its result. Explain a plausible mistake and its consequence.
- [ ] For a concept, trace the change in words or on the figure. Name what stays fixed and why.
- [ ] For runnable examples, check the expected outcome in CI. Use an independent calculation or a known result.
- [ ] For runnable examples, try a wrong result locally. Verify that the check fails for that reason, then restore the correct example.
- [ ] If you needed an unstated assumption, revise the explanation and repeat the comparison.

### Select the checks for each section

Record the purpose and use the matching checks for each task in the section. Apply the worked example checks wherever you teach a decision through a complete solution. Apply both review passes below.

**Method or evidence reference**

- [ ] For a lookup, can readers find the setting, its accepted values and the conditions under which it applies?
- [ ] Trace each scientific claim to its source or calculation. Check the named inputs, settings and time horizon where they affect the claim. Keep results that contradict the claim and state the conditions for each result. Repeat this check after a move, rewrite or split.
- [ ] When a result contradicts a prediction, does the text state the prediction and say that it failed? Numbers alone hide the failure.
- [ ] After a move, rewrite or split, list each rule, condition, warning and limitation of the source. Give its new place, or the reason to drop it.
- [ ] Compare each name of a sheet, file, column or function with the current output of the package. Add a test where the text names a set that the code defines.
- [ ] Does each figure show the case that the article is about? Compare its labels with the opening question.
- [ ] Compare the text, surrounding headings and lead-ins with the source. Keep the assumptions, qualifications, direction of the effect and scope of each cited finding.
- [ ] Follow existing links and anchors after the edit. Repeat any lookup or verification that readers need in the installed package.

**Study document**

A coauthor reads a protocol, a statistical analysis plan or a methods text without the code. Apply these checks also to text that a package generates.

- [ ] Does one passage state the primary analysis in full? It names the comparison, outcome, measure and time horizon, and the causal contrast and weights where the study has them.
- [ ] Does the text describe each analysis that the results report? Once results exist, does each analysis in the text have a result, or a statement that it was withheld or not done?
- [ ] Generate the document for unlike studies: one comparison, no washout, a negative control, a withheld result, a variable that the package computes. Check that each statement is true in each document.
- [ ] Compare each category and its count with the data. Check a variable coded as the absence of a condition.
- [ ] Replace names of variables, levels and functions with words. Keep a name only where the reader needs it to find the variable.
- [ ] Take the background, the aim and the research question from the text of the first author, when it exists. Change only what the new design forces, and add no statement. Without such a text, ask for one.
- [ ] State each design choice once, with its reason. Cut a sentence that apologises for the choice, grades it or lists what a critic could say. Limitations belong in the Discussion of the paper, and method tests in the reference of the package.
- [ ] Move a table that interrupts the plan, such as a product list, to an appendix.

**Package introduction**

- [ ] Can the reader identify the task, where the package fits and when a simpler approach suffices?
- [ ] Does the introduction explain the concepts without code? If it opens with a guide, explain why the task is already familiar.
- [ ] Can readers find the first runnable example and its prerequisites from the introduction?

**Concept**

- [ ] Show why the distinction matters. Trace one change through the diagram or explanation while holding the other inputs fixed.
- [ ] Choose a table for exact values, a figure for relationships or interactive D3 for testing a change. Explain the choice through the example.
- [ ] Check that the reader can predict a new case and explain why. Allow an answer in words.

**Coding tutorial**

- [ ] Start from the stated setup. Have the learner run each step and compare the result with an expected value.
- [ ] Leave one variation for the learner to try with less help. Give the solution after the attempt.

**Worked example**

- [ ] State the question and assumptions. Explain each choice at the point where it changes the result.
- [ ] Trace the inputs to a verified result. Identify a change that would require a different choice.

**How-to guide**

- [ ] State the goal, prerequisites and constraints. Give a direct route for each supported case.
- [ ] Show how to verify success, diagnose a likely failure and undo temporary setup where needed.

### Pass 1. Review the reasoning

- [ ] Name the closest existing example. For a new article, explain why that example cannot cover the task.
- [ ] Group variants by the decision they share. Explain what changes and verify a call for each supported variant.
- [ ] Identify what the learner already knows and the task they can perform by the end.
- [ ] Does the opening explain the actual problem and where the package helps? Cut any invented conversation or sequence of requests that delays it.
- [ ] Can the reader see why each new concept helps? Check that the example makes the problem clear before introducing the solution.
- [ ] At first use, can readers name an example of each term without consulting a previous lesson?
- [ ] Before each command, can they say why they need it and what the result can establish?
- [ ] Would a practitioner perform the correction this way? Reorder the records and verify that the same observation changes.
- [ ] Does the debugging example inspect the actual calculation? Run the displayed commands in the stated environment.
- [ ] Change one thing at a time. Keep the same example through the difficulty, the fix and the check.
- [ ] Give enough information to answer each question. Identify the misunderstanding a wrong answer would expose.
- [ ] Explain why the answer follows. Show how to recognise and correct a plausible mistake.

[Diátaxis on tutorials](https://diataxis.fr/tutorials/) covers early results and expected output. [The Carpentries on practice](https://carpentries.github.io/instructor-training/02-practice-learning.html) covers feedback and misconceptions. [NSW guidance on cognitive load](https://education.nsw.gov.au/about-us/education-data-and-research/cese/publications/practical-guides-for-educators/cognitive-load-theory-in-practice) covers worked examples and independent practice.

### Independent prose review

- [ ] When writeit is available, run `writeit::text_notes(files)` on the article sources and any lesson text. Review each match in context. A reader instruction can be appropriate in a tutorial.
- [ ] A different reader MUST read each new or changed sentence, including generated text, headings, aims, labels and captions.
- [ ] Check paragraphs generated by code against the applicable word limits after expansion.
- [ ] Use [Prose patterns](https://www.rwhite.no/writeit/articles/prose-patterns.html) for examples. Flag each problem with the original words, the pattern and a plain replacement or deletion.
- [ ] Check for staged questions, invented urgency, stock transitions, unnecessary contrasts and repeated conclusions. Read adjacent paragraphs together for repeated sentence patterns.
- [ ] Cut sentences that repeat a table, result or heading. Keep useful references, interpretation and technical qualifications.
- [ ] The writer MUST check each flag against the example and record the decision. Recheck the changed passage in context.

### Pass 2. Inspect the rendered lesson

- [ ] Build the pkgdown article. Verify its links and downloads. Inspect the archive from `R CMD build` for bundled teaching files. Remove any you find.
- [ ] Can readers distinguish the aim from the first instruction? Check the table, headings and first lines at phone width.
- [ ] Does the first layer explain the relationship before adding values? Hide the example values. Can the reviewer identify what belongs inside each part and trace every input to its destination?
- [ ] Watch from start to finish without touching the controls. Does every event in the explanation happen, including the correction and its effect?
- [ ] Read each title beside the figure with the caption hidden. Can you identify the change and where to look?
- [ ] Scroll slowly towards the figure. Check that readers can see the example before the first step advances.
- [ ] Repeat with the controls. Check pause, replay, direct selection and optional variations.
- [ ] Can readers tell when the next step starts? Check that the bar finishes as the figure changes.
- [ ] Pause midway, scroll away and switch tabs. Check that each interruption preserves the remaining time. Check the final step and replay.
- [ ] Operate the figure by keyboard. Check that automatic changes preserve focus. Inspect short windows and phone screens for clipped labels and shadows.
- [ ] With JavaScript disabled, trace the inputs and explain the result. Repeat with reduced motion enabled.
- [ ] Inspect every layer on a narrow phone and a desktop. Align repeated elements, centre short labels in their shapes and check arrow endpoints.
- [ ] Left-align explanatory text. Check line breaks, spacing and control alignment as the content changes.
- [ ] Does each visual answer a question? Check that its text alternative conveys the same result and units.
- [ ] Follow the rendered page or silent storyboard in order, without the draft notes.
- [ ] Inspect the rendered math for raw TeX.
- [ ] Run the examples from the stated starting point. Distinguish illustrative fragments from runnable code. Compare outputs, numbers, units and order.
- [ ] At each question, check titles, labels, code, highlights, captions and speech for early answers.
- [ ] Place labels near the values they describe. Keep the same names, group positions and units across examples.
- [ ] Check readability at the intended viewing size. Check contrast, clipping and caption placement. Make meaning clear without colour.
- [ ] For an interactive example, predict the result and try the change using a keyboard and a touch screen. Compare both states with the worked example. Check that the static explanation gives the same answer.
- [ ] For an interactive figure, can readers change the input directly on the figure or beside it? On a phone, check that the input and its effect stay visible together.
- [ ] Use meaningful group names in the data, diagram, script and narration. Can a reader follow one group from input to result?
- [ ] Give each figure and table a number and a descriptive title. Number figures and tables separately within each article.
- [ ] Link references such as “Figure 1” to the named item. Check that static and interactive versions share the same number.
- [ ] Open the section link on a phone. Does the named figure immediately follow the instruction? Move intervening tables or link directly to the figure.
- [ ] Compare each video diagram with the article. Keep the steps that explain the result. Remove web controls and unrelated selections.
- [ ] At phone size, mute the video. Can you identify the selected group, follow the calculation and read its result?
- [ ] Replay with sound. Does the mark move when the speaker changes group or value? Check adjacent frames for stale marks or early answers.
- [ ] Read the narration aloud without the picture. Include the visual information needed to follow the reasoning.
- [ ] Remove instructions to pause, rewind or resume. Remove timed waits for exercises. Keep natural phrasing between the question and the explanation.
- [ ] Play the video straight through. Does each change happen while the narrator describes it? Check that the lesson works without clicks.
- [ ] Check the next frame or paragraph for the actual answer and its explanation.

[Brame’s review of educational video](https://pmc.ncbi.nlm.nih.gov/articles/PMC5132380/) covers visual cues, short sections and questions. [W3C guidance on accessible media](https://www.w3.org/WAI/media/av/av-content/) covers slide legibility, captions and spoken descriptions.

### Recheck changes

- [ ] Record each problem and the correction. Repeat the affected checks on changed sections and adjacent transitions.
- [ ] Recheck every later example that uses the changed value, term, diagram or function.
- [ ] Resolve open issues before approval. Keep unchanged sections that already passed.

For slides and speech, use the corresponding skill when available.

These rules adapt the fixed rules, prose patterns and display guidance in the writeit manuscript articles. When those articles change, review the teaching examples and update the affected skills together.
