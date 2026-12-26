# CLAUDE.md

Rules for agents that work in this repository.

## This repository is public

- Use fake data only, in tests, examples, documentation and commit messages.
- Do not write the name of a study, a coauthor, a data file or a variable from a real project.

## Nothing is kept for an old format

A change MAY give a different result for the same call. Do not add a fallback, a second reader or an old default for an old file, an old argument or an old rule set. A file in an old format MUST stop with a message that names the function that writes it again. Record every change in `NEWS.md`.

## Every check is proved in both directions

Each rule has one test with an input that must fail and one with an input that must pass. Show each test red, for the stated reason, before you trust it green. Tests that start a new R session need the package installed: run them with the package in a throwaway library.

## The articles are in the package too

The seven articles of `vignettes/articles/` are one file in the package, `inst/docs/writing-a-manuscript.md`. After a change of an article or of `inst/example/manuscript.qmd`, run `Rscript dev/make_docs.R`. The test that compares them runs in the repository only, and not in `R CMD check`.

- An article has one topic and one reader. No two titles share a topic.
- An article MUST have at most 2,500 words, and a table cell at most 30. `org::words_per_file()` counts them.
- Give each new or renamed level 2 heading a line in `docs_sections` of `dev/make_docs.R` and in `tests/testthat/test-docs.R`. The other packages and the skills name these headings.
- The text before the first level 2 heading is on the website only. It MUST NOT hold a rule.

## Licensing

This package is `MIT + file LICENSE`. `LICENSE` holds exactly two lines, `YEAR:` and `COPYRIGHT HOLDER:`. `DESCRIPTION` `Authors@R` names the same holder with `role = "cph"`. The copyright holder is Richard Aubrey White.
