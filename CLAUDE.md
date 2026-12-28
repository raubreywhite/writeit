# CLAUDE.md

Rules for agents that work in this repository.

## This repository is public

- Use fake data only, in tests, examples, documentation and commit messages.
- Do not write the name of a study, a coauthor, a data file or a variable from a real project.

## Nothing is kept for an old format

A change MAY give a different result for the same call. Do not add a fallback, a second reader or an old default for an old file, an old argument or an old rule set. A file in an old format MUST stop with a message that names the function that writes it again. Record every change in `NEWS.md`.

## Every check is proved in both directions

Each rule has one test with an input that must fail and one with an input that must pass. Show each test red, for the stated reason, before you trust it green. Tests that start a new R session need the package installed: run them with the package in a throwaway library.

## The articles

An AI agent reads the articles as pkgdown publishes them, `https://www.rwhite.no/writeit/articles/<name>.md`. pbn downloads them into a project. The package holds no copy.

- An article has one topic and one reader. No two titles share a topic.
- An article MUST have at most 2,500 words, and a table cell at most 30. `org::words_per_file()` counts them.
- Give each new article a line in the table of `writing-a-manuscript.Rmd` and in `tests/testthat/test-docs.R`.
- The other packages and the skills name the articles and their level 2 headings. Before you rename one, search for its name there.

## Teaching material

Edit the teaching skills in `skills/` here. Review them when the manuscript articles change. Keep the examples fictional. The skills MUST work without the package or website.

## Licensing

This package is `MIT + file LICENSE`. `LICENSE` holds exactly two lines, `YEAR:` and `COPYRIGHT HOLDER:`. `DESCRIPTION` `Authors@R` names the same holder with `role = "cph"`. The copyright holder is Richard Aubrey White.
