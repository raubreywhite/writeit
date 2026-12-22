# One project from write_results() to check_all(), as the article "Writing a
# manuscript" writes it: a number in the text, a figure of a block without a
# format, a table with its own formatter, and a checklist. Then one change for
# each thing that makes the paper older than its numbers or its code.

path_blocks <- c(
  "blocks <- list(",
  "  slope = writeit::block(",
  "    function(results) return(results$slope),",
  "    format = \"ci\",",
  "    items = \"guide:1a\"",
  "  ),",
  "  curve = writeit::block(",
  "    function(results) return(results$curve),",
  "    figure = writeit::figure(\"fig_1_curve\", function(x) {",
  "      return(",
  "        ggplot2::ggplot(x, ggplot2::aes(x = week, y = surv)) +",
  "          ggplot2::geom_step()",
  "      )",
  "    }, formats = \"png\")",
  "  ),",
  "  weekly = writeit::block(",
  "    function(results) return(results$weekly),",
  "    format = \"weekly\",",
  "    table = writeit::table_sheet(\"tab_1\")",
  "  )",
  ")"
)

path_formatters <- c(
  "weekly <- function(x) {",
  "  return(data.frame(",
  "    Week = as.character(x$week),",
  "    Mean = writeit::house_formatters()$ci(x)",
  "  ))",
  "}"
)

path_qmd <- c(
  "---",
  "title: A made-up paper",
  "engine: knitr",
  "format: {docx: default, gfm: default}",
  "---",
  "",
  "# Methods",
  "",
  "We fitted a linear model.",
  "",
  "# Results",
  "",
  paste0(
    "The slope was `r writeit::txt(\"slope\", ",
    "path = \"../../../../results/v001/blocks.qs2\", ",
    "blocks_file = \"../../../blocks.R\")` per week. ",
    "Figure 1 shows the curve. Table 1 gives the weeks."
  ),
  "",
  "![Figure 1. The curve.](../fig_1_curve.png)",
  "",
  "```{r}",
  "#| echo: false",
  "source(\"../../../formatters.R\")",
  "values <- writeit::read_blocks(path = \"../../../../results/v001/blocks.qs2\", blocks_file = \"../../../blocks.R\")",
  "knitr::kable(weekly(values$weekly), caption = \"Table 1. The mean of each week.\")",
  "```",
  "",
  "# Discussion",
  "",
  "The score rose.",
  "",
  "## Limitations",
  "",
  "The data are made up."
)

# The files of the project that its author writes.
write_path_sources <- function(home) {
  write_lines(home, "writeit.yml", "extends: writeit_2026_12_22")
  # The analysis has a variable with the name of a house formatter.
  write_lines(home, "R/run.R", "ci <- c(0.4, 0.5)")
  write_lines(home, "manuscript/blocks.R", path_blocks)
  write_lines(home, "manuscript/formatters.R", path_formatters)
  write_lines(
    home,
    "guidelines/guide.yml",
    c(
      "id: guide",
      "title: A guide",
      "items:",
      "  - item: \"1a\"",
      "    section: Results",
      "    topic: Main results",
      "    kind: result",
      "    text: Give the estimate"
    )
  )
  write_lines(
    home,
    "manuscript/built/v001_m01/resources/paper.qmd",
    path_qmd
  )
  return(invisible(home))
}

# The results of the project, with the slope `est`.
write_path_results <- function(home, est = 0.44, version = "v001") {
  weeks <- data.frame(week = 1:3, est = c(1, 2, 3), lo = 0.5, hi = 3.5)
  return(write_results(
    list(
      slope = data.frame(est = est, lo = 0.37, hi = 0.51),
      curve = data.frame(week = 0:3, surv = c(1, 0.9, 0.7, 0.6)),
      weekly = weeks
    ),
    file.path(home, "results/v001/results.qs2"),
    version = version,
    source_md5 = stats::setNames(
      unname(tools::md5sum(file.path(home, "R/run.R"))),
      "R/run.R"
    )
  ))
}

make_path_blocks <- function(home) {
  return(make_blocks(
    file.path(home, "results/v001/results.qs2"),
    file.path(home, "manuscript/blocks.R"),
    file.path(home, "results/v001/blocks.qs2"),
    home = home
  ))
}

draw_path_blocks <- function(home) {
  return(draw_blocks(
    file.path(home, "results/v001/blocks.qs2"),
    file.path(home, "manuscript/blocks.R"),
    file.path(home, "results/v001/output"),
    home = home
  ))
}

# Renders as Quarto does it, without Quarto: knitr writes the .md, and a .docx
# with its text goes beside it.
knitr_render <- function(file, folder) {
  withr::local_dir(folder)
  md <- sub("\\.qmd$", ".md", file)
  knitr::knit(file, md, quiet = TRUE, envir = new.env(parent = globalenv()))
  lines <- readLines(md)
  # Quarto removes the YAML header.
  writeLines(lines[-seq_len(which(lines == "---")[2])], md)
  write_docx_body(".", sub("\\.md$", ".docx", md), w_par("A paper."))
  return(0L)
}

# The render of the draft: Quarto when it is there. Quarto starts a new R
# session, which finds only an installed writeit, so a writeit of
# pkgload::load_all() renders with knitr_render().
path_render <- function() {
  loaded <- exists(".__DEVTOOLS__", asNamespace("writeit"), inherits = FALSE)
  if (nzchar(Sys.which("quarto")) && !loaded) {
    return(quarto_render)
  }
  return(knitr_render)
}

path_draft <- "manuscript/built/v001_m01"

# The draft `folder` with the outputs, the render and the checklist.
build_path_draft <- function(
  home,
  folder = path_draft,
  render = path_render()
) {
  utils::capture.output(
    render_built_with(
      folder,
      "manuscript/blocks.R",
      "results/v001/blocks.qs2",
      "results/v001/output",
      NULL,
      home,
      file.path(folder, "built.frozen.md5"),
      render
    ),
    type = "message"
  )
  return(make_checklists(
    folder,
    blocks_file = "manuscript/blocks.R",
    blocks_values = "results/v001/blocks.qs2",
    home = home
  ))
}

# A whole project after freeze_built(), and the table of its checklist. With
# `freeze` FALSE, the draft can be rendered again.
whole_project <- function(freeze = TRUE, env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  checklist <- build_path_draft(home)
  if (freeze) {
    freeze_built(path_draft, home = home)
  }
  return(list(home = home, checklist = checklist))
}

# The findings of check_all() on `home`.
path_findings <- function(home) {
  testthat::local_mocked_bindings(
    quit_r = function(status) return(invisible(NULL)),
    .package = "checkit"
  )
  found <- NULL
  utils::capture.output(found <- check_all(home))
  return(found)
}

# The FAIL rows of `found`, each as "<rule> <path>".
path_fails <- function(found) {
  found <- found[found$status == "FAIL", ]
  return(paste(found$rule, found$path, recycle0 = TRUE))
}

# "draft_current" on the file `file` of the output folder.
old_output <- function(file) {
  return(paste0("draft_current results/v001/output/", file))
}
old_draft <- paste("draft_current", path_draft)

# Replaces `from` with `to` in the file `rel` of `home`.
change_file <- function(home, rel, from, to) {
  lines <- readLines(file.path(home, rel))
  changed <- sub(from, to, lines, fixed = TRUE)
  stopifnot(!identical(lines, changed))
  return(writeLines(changed, file.path(home, rel)))
}

# render_built_with() on the draft of `home` with the function `render`.
render_path_draft <- function(home, render) {
  return(render_built_with(
    path_draft,
    "manuscript/blocks.R",
    "results/v001/blocks.qs2",
    "results/v001/output",
    NULL,
    home,
    NULL,
    render
  ))
}

# A library with this writeit for a new R session. pkgload::load_all() installs
# no package, so its writeit goes into a temporary library.
local_writeit_library <- function(env = parent.frame()) {
  if (!exists(".__DEVTOOLS__", asNamespace("writeit"), inherits = FALSE)) {
    return(invisible(NULL))
  }
  lib <- withr::local_tempdir(.local_envir = env)
  done <- callr::rcmd(
    "INSTALL",
    c(
      "--no-docs",
      "--no-test-load",
      "-l",
      lib,
      normalizePath(test_path("../.."))
    )
  )
  expect_identical(done$status, 0L)
  # callr gives its own process the library, and R_LIBS gives it to Quarto.
  libs <- paste(c(lib, .libPaths()), collapse = .Platform$path.sep)
  withr::local_envvar(R_LIBS = libs, .local_envir = env)
  return(invisible(NULL))
}

test_that("a project that follows the article passes check_all() with 0 FAIL, with one shape of formatters.R for all rules", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  p <- whole_project()
  found <- path_findings(p$home)
  expect_identical(path_fails(found), character(0))
  # Each rule that reads the project ran, and none gave a SKIP or a WARN.
  expect_identical(unique(found$status), "PASS")
  checkit::expect_rule_green("draft_current", found)
  expect_identical(p$checklist$Status, "numbers found")
  md <- readLines(file.path(p$home, path_draft, "resources/paper.md"))
  expect_true(any(grepl(
    "The slope was 0.44 (95% CI 0.37 to 0.51)",
    md,
    fixed = TRUE
  )))
  expect_true(any(grepl("2.00 (95% CI 0.50 to 3.50)", md, fixed = TRUE)))
})

test_that("an old draft fails: new values without a render, and a new draft passes", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project()$home
  write_path_results(home, est = 0.48)
  make_path_blocks(home)
  draw_path_blocks(home)
  found <- path_findings(home)
  checkit::expect_rule_red("draft_current", found)
  expect_identical(path_fails(found), old_draft)
  expect_match(
    found$detail[found$status == "FAIL"],
    paste0(
      path_draft,
      ": the draft is older than the values of results/v001/blocks.qs2"
    ),
    fixed = TRUE
  )
  # The frozen draft stays, and the new draft has the new number.
  new <- "manuscript/built/v001_m02"
  write_lines(home, file.path(new, "resources/paper.qmd"), path_qmd)
  build_path_draft(home, new)
  expect_identical(path_fails(path_findings(home)), character(0))
})

test_that("a draft without the record of render_built() fails", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  p <- whole_project()
  file.remove(file.path(p$home, path_draft, "resources", rendered_file))
  found <- rule_draft_current(p$home, list())
  expect_identical(path_fails(found), old_draft)
  expect_match(found$detail, "there is no record", fixed = TRUE)
})

test_that("an old figure fails: a new figure function without draw_blocks()", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project()$home
  change_file(home, "manuscript/blocks.R", "y = surv", "y = 1 - surv")
  expect_identical(
    path_fails(path_findings(home)),
    c(old_draft, old_output(c("data_behind_figures.xlsx", "fig_1_curve.png")))
  )
  # After a new draw, the draft and its copies are still old.
  draw_path_blocks(home)
  fails <- path_fails(path_findings(home))
  expect_true(old_draft %in% fails)
  expect_false(any(old_output("fig_1_curve.png") == fails))
})

test_that("a new figure without a new render fails, also when the last render had the new code, and render_built() copies the figure that it renders", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project(freeze = FALSE)$home
  figure <- "fig_1_curve.png"
  output <- file.path(home, "results/v001/output", figure)
  copy <- file.path(home, path_draft, figure)
  old <- tools::md5sum(output)[[1]]
  old_copy <- paste0("built_outputs_current ", path_draft, "/", figure)
  change_file(home, "manuscript/blocks.R", "y = surv", "y = 1 - surv")
  # This render takes the old figure, and records the new code.
  build_path_draft(home)
  expect_true(old_output(figure) %in% path_fails(path_findings(home)))
  draw_path_blocks(home)
  expect_false(tools::md5sum(output)[[1]] == old)
  fails <- path_fails(path_findings(home))
  expect_false(old_draft %in% fails)
  expect_true(old_copy %in% fails)
  # The render sees the new figure.
  seen <- NULL
  build_path_draft(home, render = function(file, folder) {
    seen <<- tools::md5sum(file.path(folder, "..", figure))[[1]]
    return(knitr_render(file, folder))
  })
  expect_identical(seen, tools::md5sum(output)[[1]])
  expect_identical(tools::md5sum(copy)[[1]], tools::md5sum(output)[[1]])
  expect_identical(path_fails(path_findings(home)), character(0))
})

# The files of a draft that is older than its record or changed after it --------

test_that("the case of review round 2: a render that gives only Markdown after a redraw stops, and check_all() fails", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project(freeze = FALSE)$home
  word <- file.path(home, path_draft, "paper.docx")
  change_file(home, "manuscript/blocks.R", "y = surv", "y = 1 - surv")
  draw_path_blocks(home)
  expect_error(
    build_path_draft(home, render = function(file, folder) {
      knitr_render(file, folder)
      unlink(file.path(folder, "paper.docx"))
      return(0L)
    }),
    "The render of paper.qmd gave no paper.docx in ",
    fixed = TRUE
  )
  expect_false(file.exists(word))
  expect_true(old_draft %in% path_fails(path_findings(home)))
  build_path_draft(home)
  expect_true(file.exists(word))
  expect_identical(path_fails(path_findings(home)), character(0))
})

test_that("draft_current fails each file of the draft that is not as the render left it", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project(freeze = FALSE)$home
  built <- file.path(home, path_draft)
  at <- function(file) return(file.path(built, file))
  cases <- list(
    "the .qmd changed" = list(
      function() {
        return(cat("More.\n", file = at("resources/paper.qmd"), append = TRUE))
      },
      "resources/paper.qmd"
    ),
    "the .md changed" = list(
      function() {
        return(cat("More.\n", file = at("resources/paper.md"), append = TRUE))
      },
      "resources/paper.md"
    ),
    "another Word file in its place" = list(
      function() return(writeLines("old", at("paper.docx"))),
      "paper.docx"
    ),
    "the Word file is gone" = list(
      function() return(unlink(at("paper.docx"))),
      "paper.docx"
    ),
    "the Word file has another name" = list(
      function() return(file.rename(at("paper.docx"), at("other.docx"))),
      c("paper.docx", "other.docx")
    ),
    "an old checklist in its place" = list(
      function() return(writeLines("old", at("checklist_guide.docx"))),
      "checklist_guide.docx"
    ),
    "a checklist that the build did not write" = list(
      function() return(writeLines("old", at("checklist_old.docx"))),
      "checklist_old.docx"
    ),
    "a figure copied by hand" = list(
      function() return(writeLines("new", at("fig_1_curve.png"))),
      "fig_1_curve.png"
    )
  )
  for (name in names(cases)) {
    build_path_draft(home)
    expect_identical(nrow(rule_draft_current(home, list())), 0L, info = name)
    cases[[name]][[1]]()
    expect_identical(
      path_fails(rule_draft_current(home, list())),
      paste0(old_draft, "/", cases[[name]][[2]]),
      info = name
    )
    unlink(at("other.docx"))
  }
  # A .qmd with a new name leaves the Word file of the old name.
  build_path_draft(home)
  file.rename(at("resources/paper.qmd"), at("resources/article.qmd"))
  build_path_draft(home)
  expect_identical(
    path_fails(rule_draft_current(home, list())),
    paste0(old_draft, "/paper.docx")
  )
})

test_that("each stop of render_built() leaves no record, no Word file and no .md of an earlier render", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  built <- file.path(home, path_draft)
  left <- c("paper.docx", "resources/paper.md", "resources/rendered.tsv")
  # render_built_with() with the arguments of the project, or those of `...`.
  render <- function(...) {
    args <- list(
      folder = path_draft,
      blocks_file = "manuscript/blocks.R",
      blocks_values = "results/v001/blocks.qs2",
      output = "results/v001/output",
      formatters_file = NULL,
      home = home,
      manifest = NULL,
      render = knitr_render
    )
    return(do.call(render_built_with, utils::modifyList(args, list(...))))
  }
  stops <- list(
    "no values file" = list(blocks_values = "none.qs2"),
    "values file is no string" = list(blocks_values = 1),
    "no blocks file" = list(blocks_file = "none.R"),
    "a blocks file of another shape" = list(blocks_file = "R/run.R"),
    "no formatters file" = list(formatters_file = "none.R"),
    "no output folder" = list(output = "none"),
    "output is no string" = list(output = NA_character_),
    "a render that stops" = list(render = function(file, folder) stop("no")),
    "a render that fails" = list(render = function(file, folder) return(1L)),
    "a render without files" = list(render = function(file, folder) return(0L))
  )
  for (name in names(stops)) {
    render()
    expect_identical(
      file.exists(file.path(built, left)),
      rep(TRUE, 3),
      info = name
    )
    expect_error(do.call(render, stops[[name]]), info = name)
    expect_identical(
      file.exists(file.path(built, left)),
      rep(FALSE, 3),
      info = name
    )
  }
  # A reference.qmd stops too, and reference.docx stays.
  render()
  write_lines(home, file.path(path_draft, "resources/reference.docx"), "styles")
  write_lines(home, file.path(path_draft, "resources/reference.qmd"), "x")
  expect_error(render(), "would write over reference.docx", fixed = TRUE)
  expect_identical(file.exists(file.path(built, left)), rep(FALSE, 3))
  expect_true(file.exists(file.path(built, "resources/reference.docx")))
  # Without a .qmd file, nothing tells the names, so only the record goes.
  unlink(file.path(built, "resources/reference.qmd"))
  render()
  unlink(file.path(built, "resources/paper.qmd"))
  expect_error(render(), "There is no .qmd file", fixed = TRUE)
  expect_false(file.exists(file.path(built, "resources/rendered.tsv")))
})

test_that("draft_current fails each file of resources/ that changed or went after the render, at any depth, and no file that Quarto wrote or that came later", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project(freeze = FALSE)$home
  at <- function(file) return(file.path(path_draft, "resources", file))
  sources <- c(
    "parts/_methods.qmd",
    "parts/deep/table.md",
    "helper.R",
    "refs.bib",
    "reference.docx",
    ".Rprofile",
    "paper.html",
    "paper.pdf",
    "paper.tex",
    "_freeze.R"
  )
  written <- c(
    "paper_files/figure-docx/a.png",
    "paper_cache/a.rdb",
    ".quarto/x.json",
    "_freeze/paper/execute-results/docx.json",
    "~$reference.docx"
  )
  for (file in c(sources, written)) {
    write_lines(home, at(file), "# one")
  }
  # The fake reference.docx is no Word file, so no make_checklists() here.
  render_path_draft(home, knitr_render)
  current <- function() return(path_fails(rule_draft_current(home, list())))
  expect_identical(current(), character(0))
  for (file in sources) {
    write_lines(home, at(file), "# two")
    expect_identical(current(), paste("draft_current", at(file)))
    unlink(file.path(home, at(file)))
    expect_identical(current(), paste("draft_current", at(file)))
    write_lines(home, at(file), "# one")
  }
  for (file in c(written, "new.R")) {
    write_lines(home, at(file), "# two")
  }
  expect_identical(current(), character(0))
})

test_that("render_built() stops when a recorded file changes or goes away during the render, and leaves no record", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  built <- file.path(home, path_draft)
  record <- file.path(built, "resources", rendered_file)
  # An extra format: the first build makes paper.html, and the second build
  # takes it for a source and writes it again.
  count <- 0
  with_html <- function(file, folder) {
    count <<- count + 1
    writeLines(paste("html", count), file.path(folder, "paper.html"))
    return(knitr_render(file, folder))
  }
  render_path_draft(home, with_html)
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
  expect_error_full(
    render_path_draft(home, with_html),
    paste0(
      built,
      "/resources/paper.html changed or went away during the render, so ",
      "writeit::render_built() wrote no record. The YAML header of a .qmd ",
      "file MUST hold only format: {docx: default, gfm: default}. Delete the ",
      "file if an extra format wrote it."
    )
  )
  expect_false(file.exists(record))
  expect_identical(path_fails(rule_draft_current(home, list())), old_draft)
  unlink(file.path(built, "resources/paper.html"))
  # A second source removes or changes a file of the first one.
  write_lines(home, file.path(path_draft, "resources/z.qmd"), path_qmd)
  write_lines(home, file.path(path_draft, "resources/helper.R"), "one")
  render_path_draft(home, knitr_render)
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
  changes <- list(
    "paper.docx" = unlink,
    "resources/paper.md" = unlink,
    "paper.docx" = function(file) return(writeLines("old", file)),
    "resources/helper.R" = unlink,
    "resources/helper.R" = function(file) return(writeLines("two", file)),
    "fig_1_curve.png" = unlink
  )
  for (i in seq_along(changes)) {
    write_lines(home, file.path(path_draft, "resources/helper.R"), "one")
    file <- names(changes)[i]
    expect_error(
      render_path_draft(home, function(name, folder) {
        status <- knitr_render(name, folder)
        if (name == "z.qmd") {
          changes[[i]](file.path(built, file))
        }
        return(status)
      }),
      paste0(built, "/", file, " changed or went away during the render"),
      fixed = TRUE
    )
    expect_false(file.exists(record), info = file)
  }
})

test_that("draft_current fails a file that is absent, also when the record holds NA for it", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  render_path_draft(home, knitr_render)
  record <- file.path(home, path_draft, "resources", rendered_file)
  lines <- readLines(record)
  writeLines(sub("^paper[.]docx\t.*$", "paper.docx\tNA", lines), record)
  fails <- paste0(old_draft, "/paper.docx")
  expect_identical(path_fails(rule_draft_current(home, list())), fails)
  unlink(file.path(home, path_draft, "paper.docx"))
  expect_identical(path_fails(rule_draft_current(home, list())), fails)
})

test_that("with Quarto, a draft with a figure, a bibliography and a reference.docx renders twice, and freeze: true gives no old number", {
  skip_if_not(nzchar(Sys.which("quarto")), "quarto is not on the PATH")
  local_writeit_library()
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  resources <- file.path(home, path_draft, "resources")
  qmd <- sub(
    "engine: knitr",
    "engine: knitr\nbibliography: refs.bib\nexecute:\n  freeze: true",
    path_qmd,
    fixed = TRUE
  )
  qmd <- sub("The score rose.", "The score rose [@doe2020].", qmd, fixed = TRUE)
  writeLines(qmd, file.path(resources, "paper.qmd"))
  writeLines(
    "@article{doe2020, author = {Doe, Jane}, title = {A title}, journal = {J}, year = {2020}}",
    file.path(resources, "refs.bib")
  )
  # reference.docx is the default one of Pandoc.
  system2(
    Sys.which("quarto"),
    c(
      "pandoc",
      "-o",
      shQuote(file.path(resources, "reference.docx")),
      "--print-default-data-file",
      "reference.docx"
    )
  )
  expect_true(file.exists(file.path(resources, "reference.docx")))
  cells <- function() {
    xml <- xml2::read_xml(unz(
      file.path(home, path_draft, "paper.docx"),
      "word/document.xml"
    ))
    return(xml2::xml_text(xml2::xml_find_all(xml, "//w:tbl//w:tc")))
  }
  for (i in 1:2) {
    build_path_draft(home, render = quarto_render)
    expect_identical(path_fails(path_findings(home)), character(0))
    expect_identical(cells()[6], "2.00 (95% CI 0.50 to 3.50)")
  }
  # Quarto writes _freeze/ only in a Quarto project. Its folder .quarto/ holds a
  # name with capital letters, which the rule lower_case_names of checkit fails.
  writeLines(
    c("project:", "  type: default"),
    file.path(resources, "_quarto.yml")
  )
  build_path_draft(home, render = quarto_render)
  expect_true(dir.exists(file.path(resources, "_freeze")))
  results <- file.path(home, "results/v001/results.qs2")
  x <- qs2::qs_read(results)
  x$weekly$est[2] <- 2.5
  qs2::qs_save(x, results)
  make_path_blocks(home)
  draw_path_blocks(home)
  build_path_draft(home, render = quarto_render)
  expect_identical(cells()[6], "2.50 (95% CI 0.50 to 3.50)")
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
})

test_that("with Quarto, an included .qmd with another row of a block fails the draft until the next render", {
  skip_if_not(nzchar(Sys.which("quarto")), "quarto is not on the PATH")
  local_writeit_library()
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  part <- file.path(path_draft, "resources/parts/_row.qmd")
  text <- paste0(
    "Row `r writeit::txt(\"weekly\", row = 1, col = \"Mean\", ",
    "path = \"../../../../results/v001/blocks.qs2\", ",
    "blocks_file = \"../../../blocks.R\")`."
  )
  write_lines(home, part, text)
  cat(
    "\n{{< include parts/_row.qmd >}}\n",
    file = file.path(home, path_draft, "resources/paper.qmd"),
    append = TRUE
  )
  make_path_blocks(home)
  draw_path_blocks(home)
  build_path_draft(home, render = quarto_render)
  word <- function() {
    xml <- xml2::read_xml(unz(
      file.path(home, path_draft, "paper.docx"),
      "word/document.xml"
    ))
    return(xml2::xml_text(xml))
  }
  expect_true(grepl("Row 1.00 (95%", word(), fixed = TRUE))
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
  change_file(home, part, "row = 1", "row = 2")
  expect_identical(
    path_fails(rule_draft_current(home, list())),
    paste("draft_current", part)
  )
  build_path_draft(home, render = quarto_render)
  expect_true(grepl("Row 2.00 (95%", word(), fixed = TRUE))
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
})

test_that("draft_current passes a draft whose text files got the line ends CR LF, and a Word lock file", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project(freeze = FALSE)$home
  built <- file.path(home, path_draft)
  write_lines(home, file.path(path_draft, "resources/helper.R"), c("a", "b"))
  build_path_draft(home)
  for (file in paste0("resources/", c("paper.qmd", "paper.md", "helper.R"))) {
    lines <- readLines(file.path(built, file))
    writeBin(
      charToRaw(paste0(lines, "\r\n", collapse = "")),
      file.path(built, file)
    )
  }
  writeLines("lock", file.path(built, "~$paper.docx"))
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
})

test_that("file_digest() ignores a carriage return at a line end in a text source only, and draft_current fails such a change of another file", {
  folder <- withr::local_tempdir()
  digest <- function(name, bytes) {
    file <- file.path(folder, name)
    writeBin(as.raw(bytes), file)
    return(file_digest(file))
  }
  lf <- c(65, 10, 66, 10)
  crlf <- c(65, 13, 10, 66, 13, 10)
  text <- c(
    "qmd",
    "R",
    "md",
    "bib",
    "csl",
    "yml",
    "yaml",
    "tsv",
    "csv",
    "txt",
    "lua"
  )
  for (name in paste0("a.", text)) {
    expect_identical(digest(name, crlf), digest(name, lf), info = name)
    # A carriage return in a line is a change.
    expect_false(
      digest(name, c(65, 13, 66)) == digest(name, c(65, 66)),
      info = name
    )
  }
  for (name in c(
    "a.bin",
    "a.docx",
    "a.png",
    "a.html",
    "a.pdf",
    "a",
    "a.md.bin",
    "amd"
  )) {
    expect_false(digest(name, crlf) == digest(name, lf), info = name)
    expect_identical(
      digest(name, crlf),
      unname(tools::md5sum(file.path(folder, name))),
      info = name
    )
  }
  # The case of review round 5: numbers in a binary file of resources/.
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  data <- file.path(path_draft, "resources/data.bin")
  writeBin(as.raw(crlf), file.path(home, data))
  render_path_draft(home, knitr_render)
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
  writeBin(as.raw(lf), file.path(home, data))
  expect_identical(
    path_fails(rule_draft_current(home, list())),
    paste("draft_current", data)
  )
})

test_that("with Quarto, a second render gives the new numbers of a chunk with a cache", {
  skip_if_not(nzchar(Sys.which("quarto")), "quarto is not on the PATH")
  folder <- withr::local_tempdir()
  write_lines(
    folder,
    "p.qmd",
    c(
      "---",
      "engine: knitr",
      "format: {docx: default, gfm: default}",
      "---",
      "",
      "```{r}",
      "#| cache: true",
      "cat(readLines(\"value.txt\"))",
      "```"
    )
  )
  for (value in c("first 1", "second 2")) {
    write_lines(folder, "value.txt", value)
    utils::capture.output(quarto_render("p.qmd", folder), type = "message")
    expect_true(any(grepl(
      value,
      readLines(file.path(folder, "p.md")),
      fixed = TRUE
    )))
  }
})

test_that("with Quarto, the Word file holds each cell of the table of a block, and the figure as draw_blocks() wrote it", {
  skip_if_not(nzchar(Sys.which("quarto")), "quarto is not on the PATH")
  local_writeit_library()
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  build_path_draft(home, render = quarto_render)
  docx <- file.path(home, path_draft, "paper.docx")
  out <- withr::local_tempdir()
  utils::unzip(docx, exdir = out)
  document <- xml2::read_xml(file.path(out, "word/document.xml"))
  cells <- xml2::xml_text(xml2::xml_find_all(document, "//w:tbl//w:tc"))
  expect_identical(
    cells,
    c(
      "Week",
      "Mean",
      "1",
      "1.00 (95% CI 0.50 to 3.50)",
      "2",
      "2.00 (95% CI 0.50 to 3.50)",
      "3",
      "3.00 (95% CI 0.50 to 3.50)"
    )
  )
  expect_identical(
    unname(tools::md5sum(list.files(
      file.path(out, "word/media"),
      full.names = TRUE
    ))),
    unname(tools::md5sum(file.path(
      home,
      "results/v001/output/fig_1_curve.png"
    )))
  )
  expect_identical(path_fails(path_findings(home)), character(0))
})

test_that("an old table fails: new values without draw_blocks()", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project()$home
  results <- file.path(home, "results/v001/results.qs2")
  x <- qs2::qs_read(results)
  x$weekly$est[2] <- 2.5
  qs2::qs_save(x, results)
  make_path_blocks(home)
  expect_identical(
    path_fails(path_findings(home)),
    c(old_draft, old_output("tables.xlsx"))
  )
})

test_that("a changed formatter fails the table, the figure and the draft", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project()$home
  change_file(
    home,
    "manuscript/formatters.R",
    "as.character(x$week)",
    "paste(\"Week\", x$week)"
  )
  found <- path_findings(home)
  expect_identical(
    path_fails(found),
    c(
      old_draft,
      old_output(c("data_behind_figures.xlsx", "fig_1_curve.png", "tables.xlsx"))
    )
  )
  expect_match(
    found$detail[found$status == "FAIL"][1],
    "the draft is older than the code of blocks.R or formatters.R",
    fixed = TRUE
  )
})

test_that("a new format of a block fails the draft only", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project()$home
  write_lines(
    home,
    "manuscript/formatters.R",
    c(path_formatters, "own <- function(x) return(\"a\")")
  )
  draw_path_blocks(home)
  build <- function() {
    return(render_built_with(
      path_draft,
      "manuscript/blocks.R",
      "results/v001/blocks.qs2",
      "results/v001/output",
      NULL,
      home,
      NULL,
      knitr_render
    ))
  }
  build()
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
  change_file(
    home,
    "manuscript/blocks.R",
    "format = \"ci\"",
    "format = \"own\""
  )
  expect_identical(path_fails(rule_draft_current(home, list())), old_draft)
})

test_that("another version label in the manifest fails", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project()$home
  write_path_results(home, version = "v099")
  make_path_blocks(home)
  found <- path_findings(home)
  # The stamp of the values holds the version too, so the draft is old.
  expect_identical(
    path_fails(found),
    c("results_contract results/v001/results.qs2", old_draft)
  )
  expect_match(
    found$detail[found$rule == "results_contract"],
    "the manifest has the version \"v099\", and the label of the folder is v001",
    fixed = TRUE
  )
})

test_that("a new figure number alone does not fail the draft in draft_current, and leaves the figure to draw", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project()$home
  change_file(home, "manuscript/blocks.R", "fig_1_curve", "fig_2_curve")
  expect_identical(
    path_fails(rule_draft_current(home, list())),
    old_output(c(
      "data_behind_figures.xlsx",
      "fig_1_curve.png",
      "fig_2_curve.png"
    ))
  )
  draw_path_blocks(home)
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
})

test_that("draft_current fails a figure that something else wrote, and names an error in place of a stop", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project()$home
  figure <- file.path(home, "results/v001/output/fig_1_curve.png")
  writeLines("mine", figure)
  found <- rule_draft_current(home, list())
  expect_identical(path_fails(found), old_output("fig_1_curve.png"))
  expect_match(
    found$detail,
    "did not write the file that is there",
    fixed = TRUE
  )
  write_lines(home, "manuscript/formatters.R", "k <- Sys.time()")
  found <- rule_draft_current(home, list())
  expect_identical(
    path_fails(found),
    c(old_draft, "draft_current results/v001/blocks.qs2")
  )
  expect_match(
    found$detail,
    "manuscript/formatters.R:1: the top level",
    fixed = TRUE
  )
})

test_that("draft_current gives a SKIP without a draft and without values", {
  found <- rule_draft_current(withr::local_tempdir(), list())
  expect_identical(found$status, "SKIP")
  expect_identical(
    found$detail,
    "there is no draft and no file results/{version}/blocks.qs2"
  )
})

test_that("a failed render leaves no record of an earlier render", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  render <- function(status) {
    return(render_built_with(
      path_draft,
      "manuscript/blocks.R",
      "results/v001/blocks.qs2",
      "results/v001/output",
      NULL,
      home,
      NULL,
      function(file, folder) {
        knitr_render(file, folder)
        return(status)
      }
    ))
  }
  record <- file.path(home, path_draft, "resources", rendered_file)
  render(0L)
  expect_true(file.exists(record))
  expect_error(render(1L), "with status 1", fixed = TRUE)
  expect_false(file.exists(record))
  expect_false(file.exists(file.path(home, path_draft, "paper.docx")))
  unlink(file.path(home, "results/v001/blocks.qs2"))
  expect_error(render(0L), "Write it with writeit::make_blocks()", fixed = TRUE)
})

test_that("the record of a draft does not change with the name and the formats of a figure, and changes with its width", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  code <- function() {
    return(rendered_record(
      home,
      "manuscript/blocks.R",
      "results/v001/blocks.qs2",
      NULL
    )[["code"]])
  }
  want <- code()
  # figure() without the argument formats draws a PDF.
  change_file(home, "manuscript/blocks.R", "}, formats = \"png\")", "})")
  change_file(home, "manuscript/blocks.R", "fig_1_curve", "fig_2_curve")
  expect_identical(code(), want)
  change_file(home, "manuscript/blocks.R", "})", "}, width = 4)")
  expect_false(identical(code(), want))
})
