---
name: tutorial-writing
description: Draft or review teaching material, including package vignettes, pkgdown articles, slide text and spoken scripts. Use before writing examples or approving a lesson.
---

# Write a tutorial

Start with the question the reader needs to answer. Name the data, the decision and the result they need. Explain the idea before showing syntax.

## Give each abstraction a purpose

Every abstraction MUST solve a problem the learner has already experienced in the example.

Start with the simplest approach the learner knows. Let it work. Change one requirement and show where that approach becomes awkward or gives a wrong answer. Ask the learner to identify the problem before naming the new idea. Apply it to the same example and check the result.

For example, sum daily visits in a regional file. Copy the script for two other regions. The report now needs Monday only. Update two scripts. Show the remaining script adding Monday's eight visits to Tuesday's twelve. Ask which total needs correcting before introducing a shared function.

Repeat this check for each new idea, even halfway through a lesson. If the example already uses the proposed solution, simplify the starting point. If the example still works well, explain when to keep it simple.

## Choose the example

Use the smallest example that still shows why the choice matters. Give the reader enough information to predict the result. Use the same names and values in the explanation, diagram, example and output.

For example, a clinic recorded eight visits by children on Monday and twelve on Tuesday. How many visits did children make? The counts give twenty visits. A child could visit twice, so the counts cannot tell us how many children came.

## Edit the words

Apply these rules to headings, diagram labels, captions and speech as well as paragraphs.

- Name the actor and the action. Replace “The selection process is performed” with “The function selects visits by age group.”
- Keep facts that affect interpretation. Name the group, unit, period and comparison where a reader could mistake them.
- Remove promises, slogans, metaphors, stock transitions and praise. Delete a closing summary if it repeats the result.
- Keep a question if the answer changes what the learner does or predicts. Give the answer where they can check it.
- Use the same term for the same thing. Define a technical term when the reader first needs it.
- Keep instructions within 20 words and descriptions within 25 words per sentence. Split at the change of thought.
- Keep a qualification that changes the claim. Remove a hedge only after checking the evidence.

## Write a vignette or article

State when to use the method and what the example assumes. Put each explanation next to the code it explains. Show the relevant output and explain how to recognise a wrong result. Keep runnable code, links and warnings intact during a prose edit.

For example, replace “We will now explore the output” with “The second entry contains 33 adult visits.” Explain why it is second if the reader relies on order.

## Review checklist

Use a fresh copy for each lesson or article. Record the version and the page, cue or output that supports each tick. Explain any item that does not apply. Leave unverified items open.

Our workflow requires both passes after drafting. Complete them before paid narration or publication. The sources below inform the checks. The review schedule and any local duration or word limits are editorial decisions.

### Pass 1. Review the reasoning

- [ ] Identify what the learner already knows and the task they can perform by the end.
- [ ] Start with a familiar approach that works. Show a useful result early.
- [ ] For each abstraction, point to the earlier problem it solves. Check that the starting example does not already use it.
- [ ] Change one thing at a time. Keep the same example through the difficulty, the fix and the check.
- [ ] Give enough information to answer each question. Identify the misunderstanding a wrong answer would expose.
- [ ] Explain why the answer follows. Show how to recognise and correct a plausible mistake.
- [ ] After a worked example, let the learner try a variation with less help. Supply a way to check it.

[Diátaxis on tutorials](https://diataxis.fr/tutorials/) covers early results and expected output. [The Carpentries on practice](https://carpentries.github.io/instructor-training/02-practice-learning.html) covers feedback and misconceptions. [NSW guidance on cognitive load](https://education.nsw.gov.au/about-us/education-data-and-research/cese/publications/practical-guides-for-educators/cognitive-load-theory-in-practice) covers worked examples and independent practice.

### Pass 2. Inspect the rendered lesson

- [ ] Follow the rendered page or silent storyboard in order, without the draft notes.
- [ ] Run the examples from the stated starting point. Distinguish illustrative fragments from runnable code. Compare outputs, numbers, units and order.
- [ ] Stop at each question. Check titles, labels, code, highlights, captions and speech for early answers. Leave time to respond.
- [ ] Place labels near the values they describe. Keep the same names, group positions and units across examples.
- [ ] Check readability at the intended viewing size. Check contrast, clipping and caption placement. Make meaning clear without colour.
- [ ] Read the narration aloud without the picture. Include the visual information needed to follow the reasoning.
- [ ] Match each cue to the relevant change on screen. Break at a change of idea. Remove distractions and repeated explanations.
- [ ] Check the next frame or paragraph for the actual answer and its explanation.

[Brame’s review of educational video](https://pmc.ncbi.nlm.nih.gov/articles/PMC5132380/) covers visual cues, short sections and questions. [W3C guidance on accessible media](https://www.w3.org/WAI/media/av/av-content/) covers slide legibility, captions and spoken descriptions.

### Recheck changes

- [ ] Record each problem and the correction. Repeat the affected checks on changed sections and adjacent transitions.
- [ ] Recheck every later example that uses the changed value, term, diagram or function.
- [ ] Resolve open issues before approval. Stop when both passes are complete. Keep unchanged sections that already passed.

For slides and speech, use the corresponding skill when available.

These rules adapt the fixed rules, prose patterns and display guidance in the writeit manuscript articles. When those articles change, review the teaching examples and update the affected skills together.
