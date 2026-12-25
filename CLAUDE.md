# CLAUDE.md

Rules for agents that work in this repository.

## This repository is public

- Use fake data only, in tests, examples, documentation and commit messages.
- Do not write the name of a study, a coauthor, a data file or a variable from a real project.

## Nothing is kept for an old format

A change MAY give a different result for the same call. Do not add a fallback, a second reader or an old default for an old file, an old argument or an old rule set. A file in an old format MUST stop with a message that names the function that writes it again. Record every change in `NEWS.md`.

## Every check is proved in both directions

Each rule has one test with an input that must fail and one with an input that must pass. Show each test red, for the stated reason, before you trust it green. Tests that start a new R session need the package installed: run them with the package in a throwaway library.

## The article is in the package too

After a change of `vignettes/articles/writing-a-manuscript.Rmd` or of `inst/example/manuscript.qmd`, run `Rscript dev/make_docs.R`. It writes `inst/docs/writing-a-manuscript.md`. The test that compares the two runs in the repository only, and not in `R CMD check`.

## Licensing

This package is `MIT + file LICENSE`. `LICENSE` holds exactly two lines, `YEAR:` and `COPYRIGHT HOLDER:`. `DESCRIPTION` `Authors@R` names the same holder with `role = "cph"`. The copyright holder is Richard Aubrey White.
