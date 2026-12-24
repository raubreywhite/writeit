# One project from write_results() to check_all(), as the article "Writing a
# manuscript" writes it: a number in the text, a figure of a block without a
# format, a table with its own formatter, and a checklist. Then one change for
# each thing that makes the paper older than its numbers or its code.

test_that("a project that follows the article passes check_all() with 0 FAIL, with one shape of formatters.R for all rules", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  p <- whole_project()
  found <- path_findings(p$home, pages = path_has_pages())
  expect_identical(path_fails(found), character(0))
  # Each rule that reads the project ran. Only pointers_kept needs a second draft, and the two
  # rules on the pages need LibreOffice and a Word file of Quarto.
  pages <- if (path_has_pages()) {
    character(0)
  } else {
    c("word_pages", "word_pages_font")
  }
  expect_identical(
    found$rule[found$status != "PASS"],
    c(pages, "pointers_kept")
  )
  expect_identical(found$status[found$rule == "pointers_kept"], "SKIP")
  checkit::expect_rule_green("draft_current", found)
  expect_identical(p$checklist$Status, "numbers found")
  md <- readLines(file.path(p$home, path_draft, "resources/manuscript.md"))
  expect_true(any(grepl(
    "The slope was 0.44 (95% CI 0.37 to 0.51)",
    md,
    fixed = TRUE
  )))
  expect_true(any(grepl("2.00 (95% CI 0.50 to 3.50)", md, fixed = TRUE)))
})

test_that("the article shows the file that whole_project() renders", {
  article <- test_path("../../vignettes/articles/writing-a-manuscript.Rmd")
  skip_if_not(file.exists(article), "the article is not in the built package")
  lines <- readLines(article, encoding = "UTF-8")
  start <- grep("^```\\{r example,", lines)
  expect_length(start, 1)
  end <- start + match("```", lines[-seq_len(start)])
  shown <- capture.output(
    eval(parse(text = lines[seq(start + 1, end - 1)]), new.env())
  )
  expect_identical(shown, c("````markdown", path_qmd, "````"))
  home <- write_path_sources(withr::local_tempdir())
  expect_identical(
    readLines(file.path(home, path_draft, "resources/manuscript.qmd")),
    path_qmd
  )
})

test_that("the example names each path once, in its first chunk", {
  for (path in c("results/v001/blocks.qs2", "blocks.R")) {
    expect_identical(sum(grepl(path, path_qmd, fixed = TRUE)), 1L, info = path)
  }
  expect_length(grep("number(\"slope\")", path_qmd, fixed = TRUE), 1)
  expect_length(grep("writeit::txt(", path_qmd, fixed = TRUE), 1)
})

# The default list of pbn::create_project() for a manuscript, as writeit.yml has it.
default_sections <- c(
  "extends: writeit_2026_12_22",
  "rules:",
  "  document_sections:",
  "    documents:",
  "      manuscript:",
  "        sections:",
  "          Abstract: {max: 250}",
  "          Introduction: {max: 500}",
  "          Methods:",
  "            max: 1000",
  "            sections:",
  "              Study population:",
  "              Statistical analysis:",
  "          Results: {max: 1000}",
  "          Discussion:",
  "            max: 1200",
  "            sections:",
  "              Strengths and limitations:"
)

test_that("the example has the sections of a new pbn project, and no other one but the references", {
  expect_identical(
    grep("^#+ ", path_qmd, value = TRUE),
    c(
      "# Abstract",
      "# Introduction",
      "# Methods",
      "## Study population",
      "## Statistical analysis",
      "# Results",
      "# Discussion",
      "## Strengths and limitations",
      "# References"
    )
  )
  skip_if_not(has_pandoc(), "Pandoc is not there")
  p <- whole_project()
  write_lines(p$home, "writeit.yml", default_sections)
  found <- path_findings(p$home)
  expect_identical(path_fails(found), character(0))
  expect_identical(found$status[found$rule == "limitations_heading"], "PASS")
  expect_match(
    found$detail[found$rule == "document_sections"],
    "^manuscript: Abstract [0-9]+ of 250, .*Methods > Study population [0-9]+, .*Discussion > Strengths and limitations [0-9]+$"
  )
})

# The code of the fenced block of the article whose lines hold `text`.
article_block <- function(text) {
  article <- test_path("../../vignettes/articles/writing-a-manuscript.Rmd")
  skip_if_not(file.exists(article), "the article is not in the built package")
  lines <- readLines(article, encoding = "UTF-8")
  at <- grep(text, lines, fixed = TRUE)[1]
  fence <- grep("^ *```", lines)
  return(lines[seq(max(fence[fence < at]) + 1, min(fence[fence > at]) - 1)])
}

test_that("the keys of a checklist file work as the article shows them, on each kind of item", {
  design <- article_block("   designs: [cohort")
  reported <- article_block("topic: \"Setting\"")
  gone <- article_block("not_applicable: \"No continuous")
  other <- sub("16b", "x", gone, fixed = TRUE)
  lines <- sub(
    "^   ",
    "",
    c(
      design,
      "   items:",
      reported,
      gone,
      sub("kind: result", "kind: prose", sub("\"x\"", "\"x1\"", other)),
      sub("kind: result", "kind: author", sub("\"x\"", "\"x2\"", other)),
      sub("\"5\"", "\"6\"", reported),
      "       designs: [case-control]"
    )
  )
  home <- withr::local_tempdir()
  write_lines(
    home,
    "guidelines/strobe.yml",
    c("id: strobe", "title: STROBE", lines)
  )
  write_lines(home, "blocks.R", path_blocks)
  write_lines(home, "draft/paper.md", "# Methods")
  got <- make_checklists(
    "draft",
    blocks_file = "blocks.R",
    blocks_values = "blocks.qs2",
    home = home,
    layout = "flat",
    rendered = FALSE
  )
  expect_identical(got$Item, c("5", "16b", "x1", "x2"))
  reason <- "not applicable: No continuous variable was categorized."
  expect_identical(got$Status, c("reported", rep(reason, 3)))
  expect_identical(got$`Reported in`[1], "SAP, Section 2")
})

test_that("the formatter points_ci of the article gives the text that the article shows, which is a result", {
  points_ci <- eval(
    parse(text = article_block("points_ci <- function(x)")),
    new.env()
  )
  text <- points_ci(data.frame(est = -2.1, lo = -3.4, hi = -0.8, digits = 1))
  article <- test_path("../../vignettes/articles/writing-a-manuscript.Rmd")
  lines <- readLines(article, encoding = "UTF-8")
  expect_true(any(grepl(text, lines, fixed = TRUE)))
  expect_true(is_result(text))
})

test_that("with Quarto, a long caption over lines gives no internal name, with gfm: default and with a width", {
  skip_if_not(nzchar(Sys.which("quarto")), "quarto is not on the PATH")
  folder <- withr::local_tempdir()
  long <- "The mean of the made-up score in each week of the follow-up, for all persons."
  image <- paste0("![Figure 1. ", long, "](../fig_1_curve.png)")
  write_lines(
    folder,
    "manuscript.qmd",
    c(
      "---",
      "format: {gfm: default}",
      "---",
      "",
      image,
      "",
      paste0(image, "{width=50%}")
    )
  )
  utils::capture.output(
    quarto_render("manuscript.qmd", folder),
    type = "message"
  )
  file <- file.path(folder, "manuscript.md")
  md <- readLines(file)
  # Quarto breaks the caption of the first image and the tag of the second.
  expect_false(any(grepl("^!.*fig_1_curve", md)))
  expect_true(any(grepl("^<img [^>]*$", md)))
  expect_true(all(trimws(text_clean_file(file)$text) == ""))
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
  write_path_draft(home, new)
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
  word <- file.path(home, path_draft, "manuscript.docx")
  change_file(home, "manuscript/blocks.R", "y = surv", "y = 1 - surv")
  draw_path_blocks(home)
  expect_error(
    build_path_draft(home, render = function(file, folder) {
      knitr_render(file, folder)
      unlink(file.path(folder, "manuscript.docx"))
      return(0L)
    }),
    "The render of manuscript.qmd gave no manuscript.docx in ",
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
        return(cat(
          "More.\n",
          file = at("resources/manuscript.qmd"),
          append = TRUE
        ))
      },
      "resources/manuscript.qmd"
    ),
    "the .md changed" = list(
      function() {
        return(cat(
          "More.\n",
          file = at("resources/manuscript.md"),
          append = TRUE
        ))
      },
      "resources/manuscript.md"
    ),
    "another Word file in its place" = list(
      function() return(writeLines("old", at("manuscript.docx"))),
      "manuscript.docx"
    ),
    "the Word file is gone" = list(
      function() return(unlink(at("manuscript.docx"))),
      "manuscript.docx"
    ),
    "the Word file has another name" = list(
      function() return(file.rename(at("manuscript.docx"), at("other.docx"))),
      c("manuscript.docx", "other.docx")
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
  file.rename(at("resources/manuscript.qmd"), at("resources/article.qmd"))
  build_path_draft(home)
  expect_identical(
    path_fails(rule_draft_current(home, list())),
    paste0(old_draft, "/manuscript.docx")
  )
})

test_that("each stop of render_built() leaves no record, no Word file and no .md of an earlier render", {
  home <- withr::local_tempdir()
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  built <- file.path(home, path_draft)
  left <- c(
    "manuscript.docx",
    "resources/manuscript.md",
    "resources/rendered.tsv"
  )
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
  unlink(file.path(built, "resources/manuscript.qmd"))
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
    "manuscript.html",
    "manuscript.pdf",
    "manuscript.tex",
    "_freeze.R"
  )
  written <- c(
    "manuscript_files/figure-docx/a.png",
    "manuscript_cache/a.rdb",
    ".quarto/x.json",
    "_freeze/manuscript/execute-results/docx.json",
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
  # An extra format: the first build makes manuscript.html, and the second build
  # takes it for a source and writes it again.
  count <- 0
  with_html <- function(file, folder) {
    count <<- count + 1
    writeLines(paste("html", count), file.path(folder, "manuscript.html"))
    return(knitr_render(file, folder))
  }
  render_path_draft(home, with_html)
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
  expect_error_full(
    render_path_draft(home, with_html),
    paste0(
      built,
      "/resources/manuscript.html changed or went away during the render, so ",
      "writeit::render_built() wrote no record. The YAML header of a .qmd ",
      "file MUST hold only format: {docx: default, gfm: {wrap: none}}. Delete the ",
      "file if an extra format wrote it."
    )
  )
  expect_false(file.exists(record))
  expect_identical(path_fails(rule_draft_current(home, list())), old_draft)
  unlink(file.path(built, "resources/manuscript.html"))
  # A second source removes or changes a file of the first one.
  write_lines(home, file.path(path_draft, "resources/z.qmd"), path_qmd)
  write_lines(home, file.path(path_draft, "resources/helper.R"), "one")
  render_path_draft(home, knitr_render)
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
  changes <- list(
    "manuscript.docx" = unlink,
    "resources/manuscript.md" = unlink,
    "manuscript.docx" = function(file) return(writeLines("old", file)),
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
  writeLines(
    sub("^manuscript[.]docx\t.*$", "manuscript.docx\tNA", lines),
    record
  )
  fails <- paste0(old_draft, "/manuscript.docx")
  expect_identical(path_fails(rule_draft_current(home, list())), fails)
  unlink(file.path(home, path_draft, "manuscript.docx"))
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
    "engine: knitr\nexecute:\n  freeze: true",
    path_qmd,
    fixed = TRUE
  )
  writeLines(qmd, file.path(resources, "manuscript.qmd"))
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
      file.path(home, path_draft, "manuscript.docx"),
      "word/document.xml"
    ))
    text <- xml2::xml_text(xml2::xml_find_all(xml, "//w:tbl//w:tc"))
    return(gsub(chr(0xa0), " ", text, fixed = TRUE))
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
    file = file.path(home, path_draft, "resources/manuscript.qmd"),
    append = TRUE
  )
  make_path_blocks(home)
  draw_path_blocks(home)
  build_path_draft(home, render = quarto_render)
  word <- function() {
    xml <- xml2::read_xml(unz(
      file.path(home, path_draft, "manuscript.docx"),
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
  for (file in paste0(
    "resources/",
    c("manuscript.qmd", "manuscript.md", "helper.R")
  )) {
    lines <- readLines(file.path(built, file))
    writeBin(
      charToRaw(paste0(lines, "\r\n", collapse = "")),
      file.path(built, file)
    )
  }
  writeLines("lock", file.path(built, "~$manuscript.docx"))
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
      "format: {docx: default, gfm: {wrap: none}}",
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
  docx <- file.path(home, path_draft, "manuscript.docx")
  out <- withr::local_tempdir()
  utils::unzip(docx, exdir = out)
  document <- xml2::read_xml(file.path(out, "word/document.xml"))
  cells <- xml2::xml_text(xml2::xml_find_all(document, "//w:tbl//w:tc"))
  expect_identical(
    gsub(chr(0xa0), " ", cells, fixed = TRUE),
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
      old_output(c(
        "data_behind_figures.xlsx",
        "fig_1_curve.png",
        "tables.xlsx"
      ))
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
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
  expect_identical(
    path_fails(rule_drawings_current(home, list())),
    old_output(c(
      "data_behind_figures.xlsx",
      "fig_1_curve.png",
      "fig_2_curve.png"
    ))
  )
  draw_path_blocks(home)
  expect_identical(nrow(rule_drawings_current(home, list())), 0L)
})

test_that("drawings_current fails a figure that something else wrote, and names an error in place of a stop", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project()$home
  figure <- file.path(home, "results/v001/output/fig_1_curve.png")
  writeLines("mine", figure)
  found <- rule_drawings_current(home, list())
  expect_identical(path_fails(found), old_output("fig_1_curve.png"))
  expect_match(
    found$detail,
    "did not write the file that is there",
    fixed = TRUE
  )
  write_lines(home, "manuscript/formatters.R", "k <- Sys.time()")
  found <- rbind(
    rule_draft_current(home, list()),
    rule_drawings_current(home, list())
  )
  expect_identical(
    path_fails(found),
    c(old_draft, "drawings_current results/v001/blocks.qs2")
  )
  expect_match(
    found$detail,
    "manuscript/formatters.R:1: the top level",
    fixed = TRUE
  )
})

test_that("draft_current gives a SKIP without a draft, and drawings_current without values and drawings", {
  home <- withr::local_tempdir()
  found <- rule_draft_current(home, list())
  expect_identical(found$status, "SKIP")
  expect_identical(found$detail, "there is no draft")
  found <- rule_drawings_current(home, list())
  expect_identical(found$status, "SKIP")
  expect_identical(
    found$detail,
    "there are no block values, and no figure or table in an output folder"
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
  expect_false(file.exists(file.path(home, path_draft, "manuscript.docx")))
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

# A new run with the same values ----------------------------------------------------

test_that("a new run with the same values leaves each figure, each table and the draft current", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project()$home
  at <- function(x) return(file.path(home, "results/v001", x))
  files <- c(
    list.files(at("output"), full.names = TRUE),
    at("output.drawn.tsv")
  )
  drawn <- tools::md5sum(files)
  blocks <- tools::md5sum(at("blocks.qs2"))
  # A workbook written twice in one second has one md5, so the time tells a new write.
  old <- as.POSIXct("2020-01-01", tz = "UTC")
  Sys.setFileTime(list.files(at("output"), full.names = TRUE), old)
  # The manifest of the new results file has another element, as with another date.
  write_path_results(home, run_id = "second")
  make_path_blocks(home)
  draw_path_blocks(home)
  expect_false(identical(tools::md5sum(at("blocks.qs2")), blocks))
  expect_identical(tools::md5sum(files), drawn)
  expect_true(all(
    file.mtime(list.files(at("output"), full.names = TRUE)) == old
  ))
  expect_identical(path_fails(path_findings(home)), character(0))
})

test_that("a changed analysis file and changed value code each make the draft old, also with the same values", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- whole_project()$home
  numbers <- function() {
    return(rendered_record(
      home,
      "manuscript/blocks.R",
      "results/v001/blocks.qs2",
      NULL
    )[["numbers"]])
  }
  first <- numbers()
  write_lines(home, "R/run.R", c("ci <- c(0.4, 0.5)", "other <- 1"))
  write_path_results(home)
  make_path_blocks(home)
  second <- numbers()
  expect_false(second == first)
  expect_match(
    rule_draft_current(home, list())$detail,
    "older than the values of results/v001/blocks.qs2 or their analysis files",
    fixed = TRUE
  )
  change_file(
    home,
    "manuscript/blocks.R",
    "return(results$slope)",
    "return(as.data.frame(results$slope))"
  )
  make_path_blocks(home)
  expect_false(numbers() == second)
})
