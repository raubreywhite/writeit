# The files that the general rules read in a project of writeit, and the Word files of
# a coauthor in lower_case_names.

scope_project <- function(files = list(), env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  write_lines(home, "writeit.yml", "extends: writeit_2026_12_22")
  for (f in names(files)) {
    write_lines(home, f, files[[f]])
  }
  return(home)
}

scope_fails <- function(home, rule) {
  found <- path_findings(home)
  return(found$path[found$rule == rule & found$status %in% c("WARN", "FAIL")])
}

test_that("writeit_scope() gives the .R files of manuscript/ as code, and no file under a folder of it", {
  home <- scope_project(list(
    "R/a.R" = "a <- 1",
    "manuscript/blocks.R" = "b <- 1",
    "manuscript/built/v001_m01/resources/c.R" = "c1 <- 1",
    "manuscript/notes.txt" = "x"
  ))
  scope <- writeit_scope(home)
  want <- c("R/a.R", "manuscript/blocks.R")
  expect_identical(scope$code, want)
  expect_identical(scope$scripts, want)
  expect_identical(scope$scripts_sorted, want)
  expect_identical(writeit_scope(home, "manuscript")$code, "R/a.R")
})

test_that("each code rule reads manuscript/*.R through check_all()", {
  branch <- paste0("if (x == ", 1:16, ") return(", 1:16, ")")
  files <- list(
    cyclomatic_complexity = c("draw_f <- function(x) {", branch, "}"),
    comment_share = c("# one", "# two", "a <- 1"),
    no_environment_variables = "f <- function() return(Sys.getenv(\"A\"))",
    no_local_assign = "f <- function() a <<- 1",
    no_escape_hatches = "f <- function() return(try(1))",
    no_absolute_paths = "f <- function() return(\"/home/a/b\")",
    no_plot_title = "draw_f <- function(p) return(p + ggplot2::labs(title = \"A\"))",
    no_plot_subtitle = "draw_f <- function(p) return(p + ggplot2::labs(subtitle = \"A\"))",
    no_plot_caption = "draw_f <- function(p) return(p + ggplot2::labs(caption = \"A\"))",
    loc_per_file = paste0("a", 1:1001, " <- 1")
  )
  for (rule in names(files)) {
    home <- scope_project(list("manuscript/formatters.R" = files[[rule]]))
    expect_identical(
      scope_fails(home, rule),
      "manuscript/formatters.R",
      info = rule
    )
  }
})

test_that("normal theme code of manuscript/blocks.R passes each code rule, also in a file above 1,000 lines", {
  lines <- c(
    paste0("DRAW_K", 1:1001, " <- ", 1:1001),
    "draw_theme <- function(size = 9) {",
    "  # The font of the journal.",
    "  return(",
    "    ggplot2::theme_minimal(base_size = size) +",
    "      ggplot2::theme(plot.title = ggplot2::element_blank())",
    "  )",
    "}",
    "draw_est <- function(x) {",
    "  p <- ggplot2::ggplot(x, ggplot2::aes(term, est)) + ggplot2::geom_point()",
    "  p <- p + ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL, x = \"Term\")",
    "  p$labels$title <- NULL",
    "  return(p + draw_theme())",
    "}",
    "blocks <- list(est = writeit::block(",
    "  function(results) return(results$est),",
    "  figure = writeit::figure(\"fig_1_est\", draw_est)",
    "))"
  )
  home <- scope_project(list("manuscript/blocks.R" = lines))
  found <- path_findings(home)
  expect_identical(
    found$path[found$status %in% c("WARN", "FAIL")],
    character(0)
  )
  expect_identical(
    blocks_shape(file.path(home, "manuscript/blocks.R"))$problem,
    character(0)
  )
})

test_that("another file of manuscript/ MAY use a name of blocks.R and formatters.R, and an analysis file MUST NOT", {
  use <- "f <- function(x) return(weekly(x))"
  formatters <- "weekly <- function(x) return(x)"
  dir <- "results/v001"
  home <- scope_project(list(
    "manuscript/formatters.R" = formatters,
    "manuscript/check.R" = use
  ))
  dir.create(file.path(home, dir), recursive = TRUE)
  expect_identical(scope_fails(home, "blocks_list"), character(0))
  write_lines(home, "R/a.R", use)
  expect_identical(scope_fails(home, "blocks_list"), "R/a.R")
})

test_that("lower_case_names passes a coauthor file with a name of draft_names, and no other file with a capital letter", {
  pass <- c(
    "manuscript/manual/v001_m01_AB.docx",
    "manuscript/manual/v001_m01_ABC2_si.docx"
  )
  fail <- c(
    "manuscript/manual/v001_m01_ABCDE.docx",
    "manuscript/manual/Notes.docx",
    "manuscript/manual/old/v001_m01_AB.docx",
    "manuscript/v001_m01_AB.docx"
  )
  home <- scope_project(stats::setNames(as.list(rep("x", 6)), c(pass, fail)))
  expect_setequal(scope_fails(home, "lower_case_names"), fail)
  # Another pattern of the project holds for this rule too.
  writeLines(
    c(
      "extends: writeit_2026_12_22",
      "rules:",
      "  lower_case_names: {manual_pattern: '^Notes[.]docx$'}"
    ),
    file.path(home, "writeit.yml")
  )
  expect_setequal(
    scope_fails(home, "lower_case_names"),
    c(pass, setdiff(fail, "manuscript/manual/Notes.docx"))
  )
})
