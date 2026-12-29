---
name: article-planning
description: Plan or audit the mix and reading order of package articles, vignettes and video lessons. Use before adding a topic, grouping related functions, changing prerequisites or reviewing coverage across a collection.
---

# Plan a collection of articles

Decide what readers need to do, where they can learn it and what they need to know first. Review the collection before drafting individual articles. Use tutorial-writing for the review of each article when available.

Complete each pass in order. Record the evidence, the decision and any remaining gap at each pass. Revisit earlier decisions when later checks expose a problem.

Identify the reader's task in each section. A method reference lets readers check what a method computes. An evidence reference lets them verify a claim.

Keep a lookup example with the rule if it states who qualifies or whether a boundary value counts. An installed method reference MAY include a calculation needed to interpret the rule.

A lesson teaches readers to make a decision or use a skill in a new case. Apply the teaching rules only to lessons, including a worked example inside a reference. If readers need the installed reference, link from it to the worked example on pkgdown.

## Publish teaching material on pkgdown

Every lesson, introduction, worked example and guide made by this pipeline MUST be a website-only article. Keep the public R scripts and figures with the articles. Keep video production files in the private tutorial repository.

Use `vignettes/articles/` for the public sources. Exclude that directory in `.Rbuildignore`. Keep function help and its runnable examples in the package. Link to the article URL from the reference.

## Pass 1. Inventory the tasks and the evidence

- Read the public API, reference families, examples, article index, rendered articles and any existing course order. Check reported problems and earlier decisions.
- Run the package coverage check if available. Keep declared teaching, visible calls and verified results separate. Record the article and section for each.
- Inspect the original figures before drawing a replacement. Record which boundaries, inputs and paths explain the concept. A display of the final numbers can omit the reason they differ.
- For a recurring process, choose a diagram that works without the example values. Decide where to introduce the structure, add the example and revisit it with a different input.
- Find the table, figure or interactive example that best explains each decision. Reuse it in later lessons when the question changes.
- Group the functions by the decision a reader makes. Include decisions that involve several functions or no code.
- Identify the reader, starting knowledge and observable result for each task. Label assumptions about demand when evidence is missing.
- Separate documented example and test helpers from supported functions. Check deprecated calls against their replacements in the migration guide.

The inventory MUST account for every public function. A function with a reference page can still lack a teaching example.

For each teaching article, name a decision the reader must make in a different case. Record the information they need, a plausible wrong choice and its consequence. A working call establishes that the example runs. It cannot establish that readers can choose the method. Keep lookup and migration pages focused on their immediate tasks.

## Pass 2. Choose the mix and group related functions

Start with the closest existing example. Choose the smallest change that lets the reader complete the task.

| What the reader needs | What to provide |
|---|---|
| Understand why a choice matters | A concept explanation with a concrete example |
| Acquire a skill | A guided coding tutorial and an independent variation |
| Follow a decision through to a result | A worked example, which can sit inside another article |
| Complete a specific task with familiar tools | A how-to guide with a success check |
| Look up arguments or return values | A link to the reference |
| Look up a setting | Its accepted values and the conditions under which it applies |
| Verify a claim | The conditions, supporting and contradictory results, and their sources or calculations |

Teach one representative function where the reasoning is shared. Name the variants, explain when to choose each and verify a short call for each. Check that the main example and its variants appear together in the index where available.

For example, a clinic supplies a list of requests. Later it sends a table. Show how to register both inputs and verify that the same requests give the same results.

Check what changes in the assumptions, interpretation, failure modes and expected result. Give a new decision its own explanation. A shared name or similar syntax alone cannot justify grouping functions.

Mark each proposed change as reuse, extend, merge, split or add. A new article MUST serve an independent task that would interrupt an existing article. Give the reason. Leave working articles alone when the evidence shows no gap.

## Pass 3. Order the learning path

Start with what a new reader already knows. For each proposed article, state its prerequisites and what the reader can now do. Put each prerequisite before its first use.

When readers need to decide whether a package fits their work, the introduction SHOULD explain its purpose and concepts without code. Use the existing entry page. A small package for one familiar task MAY start with a practical guide. Record why the chosen opening fits the reader.

Move displaced teaching examples to the closest tutorial, worked example or guide. Keep variants together. Update prerequisites, links, coverage records and lesson sources.

Give the learning path a numbered order. Keep the function index, migration guide and optional procedures accessible without requiring readers to study them in sequence. Link back to the relevant prerequisite at each optional entry point.

Follow one example through adjacent articles where possible. If the data or names change, explain which decision requires the change. Keep stable identifiers when the order changes.

## Pass 4. Test the proposed order

Walk through the rendered collection from the first article. Use only the knowledge available at each step. Then enter through the function index as a returning reader.

- [ ] Can a beginner recognise the problem before encountering its solution?
- [ ] Read the openings in sequence. Cut repeated setups and questions that merely introduce the next paragraph.
- [ ] Can readers explain when the package helps, when a simpler approach suffices and where to try the first example?
- [ ] Does each new concept follow a problem the reader can recognise? Check this again wherever the concept first appears in another package.
- [ ] Can readers follow a shared example across articles, figures and lessons without relearning the labels or units?
- [ ] Does each teaching article add a decision or skill that earlier articles did not teach?
- [ ] Try the changed case using the lesson and its stated prerequisites. Record the decision, the reason and the result. Extend the explanation if the reader would have to guess.
- [ ] After a move or split, check the text, headings and lead-ins against the source. Preserve the assumptions, qualifications, direction of the effect and scope of each cited finding.
- [ ] After a move or split, follow the existing links and anchors. Repeat any lookup or verification that readers need in the installed package.
- [ ] Can a returning reader find a variant, choose it and verify the result?
- [ ] Does every supported function have a checked example? Does the inventory explain every exception?
- [ ] Does pkgdown build each article? Does the package source archive exclude the teaching material?
- [ ] Can any proposed page become a short section without losing a task or making it harder to find?

Correct failures and repeat the affected passes. Recheck adjacent transitions, links, later examples and the coverage report. If a page has yet to be built, leave its rendered review open.

## Report the decision

Give the reader task for each article. For each teaching article, give the proposed order, prerequisite, main example, variants and result check. Identify optional pages separately. List gaps and duplicated material with the smallest proposed edit and its reason. Distinguish the current site from the proposed order.

Stop when each task has a clear home, prerequisites are available at first use and the coverage check accounts for the public API. Do not set a quota for each article type.
