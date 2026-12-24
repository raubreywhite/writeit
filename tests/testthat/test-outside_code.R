# The rule draft_current on code that a file of resources/ reads from another folder.

# A draft whose resources/ holds the files `files`, a named list of lines, beside _setup.R and
# parts/a.qmd. The project has R/helper.R.
outside_project <- function(files, env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  here <- file.path(path_draft, "resources")
  write_lines(home, "R/helper.R", "x <- 1")
  write_lines(home, file.path(here, "_setup.R"), "x <- 1")
  write_lines(home, file.path(here, "parts/a.qmd"), "A text.")
  write_lines(home, file.path(here, "parts/b.R"), "x <- 1")
  for (f in names(files)) {
    write_lines(home, file.path(here, f), files[[f]])
  }
  return(home)
}

outside_details <- function(files) {
  return(outside_code_rows(outside_project(files), path_draft)$detail)
}

chunk <- function(..., header = "```{r}") {
  return(list("paper.qmd" = c("A text.", "", header, ..., "```", "")))
}

test_that("draft_current passes code of resources/, and fails code from outside it", {
  fails <- function(files) return(length(outside_details(files)) > 0)
  up <- "../../../../R/helper.R"
  good <- list(
    "no code" = list("paper.qmd" = "A text."),
    "a file beside it" = chunk("source(\"_setup.R\")"),
    "a file in a folder of resources/" = chunk(
      "base::source(file = \"parts/b.R\")"
    ),
    "a path with . and .." = chunk(
      "sys.source(\"./parts/../_setup.R\", envir = environment())"
    ),
    "a path through the folder itself" = chunk(
      "source(\"../resources/_setup.R\")"
    ),
    "read_chunk() of a file beside it" = chunk(
      "knitr::read_chunk(\"_setup.R\")"
    ),
    "child of a file beside it" = chunk(
      header = "```{r, child = \"parts/a.qmd\"}"
    ),
    "child as an option line" = chunk("#| child: parts/a.qmd"),
    "an include of a part" = list("paper.qmd" = "{{< include parts/a.qmd >}}"),
    "a part that includes one beside it" = list(
      "parts/c.qmd" = c(
        "{{< include parts/a.qmd >}}",
        "```{r, child = \"parts/a.qmd\"}",
        "```"
      )
    ),
    "a script of a folder that reads one beside resources/_setup.R" = list(
      "paper.qmd" = chunk("source(\"parts/c.R\")")[[1]],
      "parts/c.R" = "source(\"_setup.R\")"
    ),
    "a script with chdir = TRUE that reads one above it" = list(
      "paper.qmd" = chunk("source(\"parts/c.R\", chdir = TRUE)")[[1]],
      "parts/c.R" = "source(\"../_setup.R\")"
    ),
    "a script that such a script reads" = list(
      "paper.qmd" = chunk("source(\"parts/c.R\", chdir = TRUE)")[[1]],
      "parts/c.R" = "source(\"d.R\")",
      "parts/d.R" = "source(\"../_setup.R\")"
    ),
    "a comment" = chunk(paste0("# source(\"", up, "\")")),
    "a string that shows a call" = chunk(paste0("x <- 'source(\"", up, "\")'")),
    "a text that shows an include" = list(
      "paper.qmd" = "`{{{< include ../../a.qmd >}}}`"
    ),
    "a text that shows a call" = list(
      "paper.qmd" = "We ran `source(\"../../a.R\")`."
    ),
    "a column with the name source" = chunk(
      "x$source <- 1",
      "f(x, source = \"a\")"
    ),
    "the values and the blocks file" = chunk(
      "writeit::txt(\"a\", path = \"../../../../results/v001/blocks.qs2\", blocks_file = \"../../../blocks.R\")"
    ),
    "an image outside" = list("paper.qmd" = "![Figure 1. A.](../fig_1_a.png)"),
    "a chunk option without a file" = chunk(
      header = "```{r my-plot, echo = FALSE, child = NULL}"
    ),
    "source() of an expression" = chunk("source(exprs = expression(x <- 1))")
  )
  bad <- list(
    "source()" = chunk(paste0("source(\"", up, "\")")),
    "base::source()" = chunk(paste0("base::source(\"", up, "\")")),
    "source() in a function" = chunk(
      "f <- function() {",
      paste0("  return(source(file = \"", up, "\", local = TRUE)$value)"),
      "}"
    ),
    "sys.source()" = chunk(paste0(
      "sys.source(\"",
      up,
      "\", envir = globalenv())"
    )),
    "read_chunk()" = chunk(paste0("knitr::read_chunk(path = \"", up, "\")")),
    "child in the header" = chunk(
      header = paste0("```{r, child = \"", up, "\"}")
    ),
    "one of two children" = chunk(
      header = paste0("```{r x, child = c(\"parts/a.qmd\", \"", up, "\")}")
    ),
    "child as an option line" = chunk(
      "#| echo: false",
      paste0("#| child: ", up)
    ),
    "one of two children as an option line" = chunk(paste0(
      "#| child: [parts/a.qmd, ",
      up,
      "]"
    )),
    "file in the header" = chunk(
      header = paste0("```{r, file = \"", up, "\"}")
    ),
    "knit_child()" = chunk(paste0("knitr::knit_child(\"", up, "\")")),
    "an include" = list("paper.qmd" = paste0("{{< include ", up, " >}}")),
    "an include in quotes, in a part" = list(
      "parts/c.qmd" = "{{< include \"../../../../blocks.R\" >}}"
    ),
    "a script of a folder that reads one above resources/" = list(
      "paper.qmd" = chunk("source(\"parts/c.R\")")[[1]],
      "parts/c.R" = "source(\"../_setup.R\")"
    ),
    "the same script, once with chdir = TRUE and once without" = list(
      "paper.qmd" = chunk(
        "source(\"parts/c.R\", chdir = TRUE)",
        "source(\"parts/c.R\")"
      )[[1]],
      "parts/c.R" = "source(\"../_setup.R\")"
    ),
    "a script with chdir = TRUE that reads one above resources/" = list(
      "paper.qmd" = chunk("source(\"parts/c.R\", chdir = TRUE)")[[1]],
      "parts/c.R" = "source(\"../../_setup.R\")"
    ),
    "a child of a folder whose path starts at the child" = list(
      "parts/c.qmd" = c("```{r, child = \"../parts/a.qmd\"}", "```")
    ),
    "an absolute path" = chunk("source(\"/srv/code/helper.R\")"),
    "a path from the home folder" = chunk("source(\"~/code/helper.R\")"),
    "an address" = chunk("source(\"https://example.org/helper.R\")"),
    "a path that code makes" = chunk("source(file.path(\"..\", \"helper.R\"))"),
    "a path in a variable" = chunk("for (f in files) source(f)"),
    "lapply() with source()" = chunk("lapply(files, source)"),
    "a script of resources/" = list(
      "_more.R" = c("x <- 1", paste0("source(\"", up, "\")"))
    ),
    "inline code" = list(
      "paper.qmd" = "It is `r source(\"../helper.R\")$value`."
    )
  )
  expect_split(good, bad, fails)
})

test_that("the finding names the file, the line and the call, and tells what to do", {
  file <- paste0(path_draft, "/resources/paper.qmd")
  expect_identical(
    outside_details(chunk(
      "x <- 1",
      "source(\"../../../../R/helper.R\")",
      "source(path)",
      header = "```{r, child = \"../a.qmd\"}"
    )),
    paste0(
      file,
      c(
        paste0(
          ":3: the chunk option child reads code from outside resources/, so ",
          "nothing shows a change of it. Move that file into resources/, and write its path from there"
        ),
        paste0(
          ":5: source() reads code from outside resources/, so nothing shows a ",
          "change of it. Move that file into resources/, and write its path from there"
        ),
        paste0(
          ":6: source() does not name its file as one string, so nothing shows ",
          "which code it reads. Write the path of a file of resources/ there"
        )
      )
    )
  )
})

test_that("a rendered draft that reads a script outside resources/ fails draft_current, and one beside it passes", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project(freeze = FALSE)$home
  qmd <- file.path(path_draft, "resources/manuscript.qmd")
  write_lines(home, "R/helper.R", "x <- 1")
  write_lines(home, file.path(path_draft, "resources/_setup.R"), "x <- 1")
  add <- function(path) {
    lines <- readLines(file.path(home, qmd))
    lines <- lines[!grepl("^source", lines)]
    at <- grep("include: false", lines)[1]
    write_lines(home, qmd, append(lines, paste0("source(\"", path, "\")"), at))
    build_path_draft(home)
    return(path_fails(rule_draft_current(home, list())))
  }
  expect_identical(add("_setup.R"), character(0))
  expect_identical(add("../../../../R/helper.R"), paste("draft_current", qmd))
})
