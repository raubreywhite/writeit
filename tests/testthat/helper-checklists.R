# The fixtures of make_checklists(), ported from the tests of pbn
# 2026.12.20 with their inputs. test-checklists.R and test-freeze_built.R
# use them.

# Writes the lines `lines` to the file `rel` of `home`, with its folders.
write_lines <- function(home, rel, lines) {
  file <- file.path(home, rel)
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, file)
  return(invisible(file))
}

# A fake project for make_checklists() in a temporary folder: one checklist
# guidelines/mini.yml with the result items 1 and 2 and the prose item 3,
# three blocks in v01_functions/blocks.R with a project formatter, their raw
# values in v01_results/real/blocks.qs2, and the draft
# manuscript/built/v01/paper.md with the lines `md`.
checklist_project <- function(md = paper_md, env = parent.frame()) {
  home <- tempfile("writeitchecklist")
  dir.create(home)
  withr::defer(unlink(home, recursive = TRUE), envir = env)
  home <- normalizePath(home, winslash = "/")
  write_lines(
    home,
    "guidelines/mini.yml",
    c(
      "id: mini",
      "title: MINI",
      "items:",
      "  - item: \"1\"",
      "    section: Results",
      "    topic: Main results",
      "    kind: result",
      "    text: \"Give the adjusted estimate | with its 95% CI\"",
      "  - item: \"2\"",
      "    section: Results",
      "    topic: Participants",
      "    kind: result",
      "    text: \"Report the numbers of participants\"",
      "  - item: \"3\"",
      "    section: Discussion",
      "    topic: Limitations",
      "    kind: prose",
      "    text: \"Discuss limitations\""
    )
  )
  write_lines(home, "v01_functions/blocks.R", mini_blocks)
  write_lines(home, "v01_functions/formatters.R", mini_formatters)
  dir.create(file.path(home, "v01_results", "real"), recursive = TRUE)
  write_stamped(
    list(
      "Effect" = data.frame(est = 0.8, lo = 0.46, hi = 1.16, p = 0.0002),
      "Sample" = data.frame(n = 1037, total = 1509),
      "Table 1" = data.frame(
        variable = c("Maternal age", "Body mass index"),
        mean = c(30.66, 24.12),
        sd = c(4.81, 3.18)
      )
    ),
    file.path(home, "v01_results", "real", "blocks.qs2"),
    file.path(home, "v01_functions", "blocks.R")
  )
  write_lines(home, "manuscript/built/v01/paper.md", md)
  return(home)
}

mini_blocks <- c(
  "blocks <- list(",
  "  \"Effect\" = writeit::block(",
  "    function(results) results$effect,",
  "    format = \"effect\",",
  "    items = c(\"mini:1\")",
  "  ),",
  "  \"Sample\" = writeit::block(",
  "    function(results) results$sample,",
  "    format = \"n_pct\",",
  "    items = c(\"mini:2\")",
  "  ),",
  "  \"Table 1\" = writeit::block(",
  "    function(results) results$table1,",
  "    format = \"cells\",",
  "    items = c(\"mini:2\")",
  "  )",
  ")"
)

# A project formatter that returns a data.frame of two columns.
mini_formatters <- c(
  "cells <- function(x) {",
  "  return(data.frame(",
  "    variable = x$variable,",
  "    value = sprintf(\"%.1f (%.1f)\", x$mean, x$sd)",
  "  ))",
  "}"
)

# The draft: it prints every formatted string, the p-value with the
# backslash of pandoc Markdown.
paper_md <- c(
  "# A paper",
  "",
  "## Methods",
  "",
  "We describe the cohort.",
  "",
  "## Results",
  "",
  "The effect was (0.80, 95% CI 0.46 to 1.16, p \\< 0.001) in all.",
  "Of the people, 1,037 (68.7%) took part.",
  "",
  "## Table 1 {#tbl-1}",
  "",
  "| Variable | Mean (SD) |",
  "|---|---|",
  "| Maternal age | 30.7 (4.8) |",
  "| Body mass index | 24.1 (3.2) |"
)

# The draft folder of checklist_project(), relative to its home.
mini_draft <- "manuscript/built/v01"

# The functions of v01_functions/formatters.R of `home`, as a named list.
file_formatters <- function(home) {
  env <- new.env(parent = globalenv())
  sys.source(file.path(home, "v01_functions", "formatters.R"), envir = env)
  return(as.list(env))
}

# make_checklists() on the project `home` of checklist_project(), with its
# paths and formatters. `layout` and `rendered` default to the flat draft;
# the other arguments go to make_checklists().
make_mini <- function(
  home,
  ...,
  layout = "flat",
  rendered = FALSE,
  blocks_values = "v01_results/real/blocks.qs2"
) {
  return(make_checklists(
    mini_draft,
    blocks_file = "v01_functions/blocks.R",
    blocks_values = blocks_values,
    home = home,
    layout = layout,
    rendered = rendered,
    formatters = file_formatters(home),
    ...
  ))
}

# The status of each item of the table `x` of make_checklists().
statuses <- function(x) {
  return(stats::setNames(x$Status, x$Item))
}

# checklist_project() in the layout of render_built(): resources/paper.md
# with its source resources/paper.qmd, and the note resources/note.md, which
# prints the number 1,037 under its own heading.
resources_checklist_project <- function(env = parent.frame()) {
  home <- checklist_project(env = env)
  built <- file.path(home, "manuscript", "built", "v01")
  dir.create(file.path(built, "resources"))
  file.rename(
    file.path(built, "paper.md"),
    file.path(built, "resources", "paper.md")
  )
  write_lines(home, "manuscript/built/v01/resources/paper.qmd", "A paper.")
  write_lines(
    home,
    "manuscript/built/v01/resources/note.md",
    c("# Note to the author", "", "Of the people, 1,037 (68.7%) took part.")
  )
  return(home)
}

# TRUE when rmarkdown finds Pandoc.
has_pandoc <- function() {
  return(
    requireNamespace("rmarkdown", quietly = TRUE) &&
      rmarkdown::pandoc_available()
  )
}
