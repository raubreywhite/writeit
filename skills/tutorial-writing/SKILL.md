---
name: tutorial-writing
description: Draft or review teaching material, including package vignettes, pkgdown articles, slide text and spoken scripts. Use before writing examples or approving a lesson.
---

# Write a tutorial

Start with the question the reader needs to answer. Name the data, the decision and the result they need. Explain the idea before showing syntax.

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

## Review

Read the rendered material without the draft notes. Mark each sentence that adds no information or leaves a decision unexplained. Quote the words and propose a specific edit. Check each value against the executed example. For slides and speech, also apply the corresponding medium's skill.

These rules adapt the fixed rules, prose patterns and display guidance in the writeit manuscript articles. When those articles change, review the teaching examples and update the affected skills together.
