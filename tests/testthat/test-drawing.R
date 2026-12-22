# The drawing of the figures as projects draw them: a gtable, a font, a symbol, and
# the files of fake values. Then drawings_current, the rule on the drawings.

drawing_output <- "results/v001/output"

# The project of the article up to draw_blocks(), with the code `code` as the body of
# the function of the figure, as the file format `format`. `...` as in
# write_path_results().
drawing_project <- function(
  code = NULL,
  format = "png",
  ...,
  env = parent.frame()
) {
  home <- withr::local_tempdir(.local_envir = env)
  write_path_sources(home)
  if (!is.null(code)) {
    i <- grep("return(", path_blocks, fixed = TRUE)
    i <- i[i > grep("fig_1_curve", path_blocks)][1]
    lines <- c(path_blocks[seq_len(i - 1)], code, path_blocks[-seq_len(i + 3)])
    write_lines(home, "manuscript/blocks.R", lines)
  }
  change <- readLines(file.path(home, "manuscript/blocks.R"))
  change <- sub(
    "formats = \"png\"",
    paste0("formats = \"", format, "\""),
    change,
    fixed = TRUE
  )
  write_lines(home, "manuscript/blocks.R", change)
  write_path_results(home, ...)
  make_path_blocks(home)
  return(home)
}

drawing_files <- function(home) {
  return(list.files(file.path(home, drawing_output)))
}

test_that("a figure can be a gtable or another grob, also with fake values", {
  code <- c(
    gtable = "return(ggplot2::ggplotGrob(ggplot2::ggplot(x, ggplot2::aes(week, surv)) + ggplot2::geom_step()))",
    gtree = "return(grid::grobTree(grid::rectGrob(), grid::textGrob(\"week\")))"
  )
  md5 <- function(home, fake) {
    file <- value_file("fig_1_curve.png", fake)
    return(unname(tools::md5sum(file.path(home, drawing_output, file))))
  }
  for (fake in c(FALSE, TRUE)) {
    # The same page with nothing on it, or with only the label.
    empty <- drawing_project("return(grid::nullGrob())", fake = fake)
    expect_no_error(draw_path_blocks(empty))
    for (name in names(code)) {
      home <- drawing_project(code[[name]], fake = fake)
      expect_no_error(draw_path_blocks(home))
      expect_false(md5(home, fake) == md5(empty, fake), info = name)
    }
  }
  home <- drawing_project("return(list(1))")
  expect_error(
    draw_path_blocks(home),
    "It MUST return a ggplot, a patchwork or a grob, such as a gtable.",
    fixed = TRUE
  )
})

# The bytes of the PDF `file` as one string, and each compressed stream of it after
# them, unpacked.
pdf_code <- function(file) {
  bytes <- readBin(file, "raw", file.size(file))
  from <- grepRaw("stream\r?\n", bytes, all = TRUE)
  to <- grepRaw("endstream", bytes, all = TRUE)
  from <- from[!(from - 3) %in% to]
  streams <- lapply(from, function(i) {
    start <- i + grepRaw("\n", bytes[i:(i + 7)])
    end <- min(to[to > i]) - 1
    return(tryCatch(
      memDecompress(bytes[start:end], "gzip"),
      error = function(e) return(raw(0))
    ))
  })
  all <- c(bytes, unlist(streams))
  return(rawToChar(all[all != 0]))
}

test_that("a figure function that measures text leaves no Rplots.pdf in the working folder and no open device", {
  home <- drawing_project(
    "return(ggplot2::ggplotGrob(ggplot2::ggplot(x, ggplot2::aes(week, surv))))"
  )
  withr::local_dir(withr::local_tempdir())
  # testthat can have a device open, and then R opens no Rplots.pdf.
  grDevices::graphics.off()
  draw_path_blocks(home)
  expect_identical(list.files(), character(0))
  expect_null(grDevices::dev.list())
})

test_that("a PDF embeds its fonts and draws characters outside Latin-1", {
  skip_without_cairo()
  code <- paste0(
    "return(ggplot2::ggplot(x, ggplot2::aes(week, surv)) + ggplot2::geom_step() + ",
    "ggplot2::labs(x = \"a \\u2212 b \\u2265 c \\u2013 d\"))"
  )
  home <- drawing_project(code, "pdf")
  # grDevices::pdf() gives a warning for each character that it replaces.
  expect_no_warning(draw_path_blocks(home))
  file <- file.path(home, drawing_output, "fig_1_curve.pdf")
  code <- pdf_code(file)
  holds <- function(x) return(grepl(x, code, fixed = TRUE, useBytes = TRUE))
  # The PDF holds the files of its fonts, and maps a glyph to each character.
  expect_true(holds("/FontFile"))
  expect_true(all(vapply(c("<2212>", "<2265>", "<2013>"), holds, logical(1))))
})

test_that("a PDF that an earlier writeit drew with grDevices::pdf() is old, and draw_blocks() draws only it again", {
  skip_without_cairo()
  home <- drawing_project(format = "pdf")
  change_file(home, "manuscript/blocks.R", "\"pdf\"", "c(\"pdf\", \"png\")")
  # The digest of an earlier writeit named no device.
  testthat::with_mocked_bindings(
    draw_path_blocks(home),
    pdf_device_name = NULL,
    pdf_device = function(filename, width, height, ...) {
      return(grDevices::pdf(filename, width, height))
    }
  )
  file <- file.path(home, drawing_output, "fig_1_curve.pdf")
  fonts <- function() {
    return(grepl("/FontFile", pdf_code(file), fixed = TRUE, useBytes = TRUE))
  }
  expect_false(fonts())
  expect_identical(
    path_fails(rule_drawings_current(home, list())),
    old_output("fig_1_curve.pdf")
  )
  draw_path_blocks(home)
  expect_true(fonts())
  expect_identical(nrow(rule_drawings_current(home, list())), 0L)
})

test_that("a computer without cairo stops on a PDF with a clear message, uses no other device, and draws a PNG", {
  # Without cairo in R, and with a cairo_pdf() that opens no device.
  home <- drawing_project(format = "pdf")
  message <- paste(
    "The figure fig_1_curve of the block \"curve\" failed: R on this computer",
    "cannot open grDevices::cairo_pdf()"
  )
  testthat::with_mocked_bindings(
    expect_error(draw_path_blocks(home), message, fixed = TRUE),
    has_cairo = function() return(FALSE)
  )
  testthat::with_mocked_bindings(
    expect_error(draw_path_blocks(home), message, fixed = TRUE),
    cairo_pdf = function(...) return(warning("no cairo")),
    .package = "grDevices"
  )
  expect_identical(drawing_files(home), character(0))
  png <- drawing_project()
  testthat::with_mocked_bindings(
    draw_path_blocks(png),
    has_cairo = function() return(FALSE)
  )
  expect_true("fig_1_curve.png" %in% drawing_files(png))
})

test_that("a figure of fake values has the label FAKE DATA, and a figure of real values has none", {
  # A PDF of pdf() without compression and kerning holds each text as one string.
  testthat::local_mocked_bindings(
    pdf_device = function(filename, width, height, ...) {
      return(grDevices::pdf(
        filename,
        width,
        height,
        compress = FALSE,
        useKerning = FALSE
      ))
    }
  )
  label <- function(fake) {
    home <- drawing_project(format = "pdf", fake = fake)
    draw_path_blocks(home)
    file <- file.path(home, drawing_output, value_file("fig_1_curve.pdf", fake))
    text <- readLines(file, warn = FALSE)
    holds <- function(x) return(grepl(x, text, fixed = TRUE, useBytes = TRUE))
    # The axis title shows that the figure itself is there.
    return(c(
      fake = any(holds("(FAKE DATA)")),
      plot = any(holds("(week)")),
      pages = sum(holds("/Type /Page ")) == 1
    ))
  }
  expect_identical(label(TRUE), c(fake = TRUE, plot = TRUE, pages = TRUE))
  expect_identical(label(FALSE), c(fake = FALSE, plot = TRUE, pages = TRUE))
})

fake_names <- paste0(
  "fake_data_",
  c("data_behind_figures.xlsx", "fig_1_curve.png", "tables.xlsx")
)
fake_qmd <- sub("../fig_1", "../fake_data_fig_1", path_qmd, fixed = TRUE)

test_that("the files of fake values have the prefix fake_data_ from draw_blocks() to check_all(), and go when real values come", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- drawing_project(fake = TRUE)
  draw_path_blocks(home)
  expect_identical(drawing_files(home), fake_names)
  output <- file.path(home, drawing_output)
  expect_setequal(read_drawn(output)$name, fake_names)
  write_lines(home, file.path(path_draft, "resources/paper.qmd"), fake_qmd)
  build_path_draft(home, render = knitr_render)
  copies <- top_files(file.path(home, path_draft))
  expect_true(all(fake_names %in% copies))
  # Each rule knows the names. Only the warning on the fake values is left.
  found <- path_findings(home)
  expect_identical(path_fails(found), character(0))
  checkit::expect_rule_red("draft_is_real", found, level = "warn")
  checkit::expect_rule_green("drawings_current", found)
  expect_identical(
    paste(found$rule, found$status)[!found$status == "PASS"],
    "draft_is_real WARN"
  )
  # Real values.
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  expect_identical(drawing_files(home), sub("fake_data_", "", fake_names))
  fails <- path_fails(path_findings(home))
  expect_true(paste("real_values_used", path_draft) %in% fails)
  # The new render has the real image, and no copy with the prefix.
  write_lines(home, file.path(path_draft, "resources/paper.qmd"), path_qmd)
  build_path_draft(home, render = knitr_render)
  expect_false(any(startsWith(
    top_files(file.path(home, path_draft)),
    "fake_data_"
  )))
  found <- path_findings(home)
  expect_identical(unique(found$status), "PASS")
  checkit::expect_rule_green("draft_is_real", found)
  checkit::expect_rule_green("real_values_used", found)
})

test_that("drawings_current fails a numbered file of the output folder that no block names, with and without the prefix", {
  home <- drawing_project()
  draw_path_blocks(home)
  expect_identical(nrow(rule_drawings_current(home, list())), 0L)
  more <- c(
    "fake_data_fig_1_curve.png",
    "fake_data_tab_3_x.csv",
    "fig_9_map.pdf",
    "tab_2_x_external.txt"
  )
  # An item without a number is a file of the analysis.
  for (f in c(more, "nonum_note.txt", "readme.txt")) {
    write_lines(home, file.path(drawing_output, f), "x")
  }
  found <- rule_drawings_current(home, list())
  checkit::expect_rule_red("drawings_current", found)
  expect_identical(path_fails(found), old_output(more))
  expect_match(found$detail, ": no block has it$")
  # Without values, nothing drew the files.
  unlink(file.path(home, "results/v001/blocks.qs2"))
  found <- rule_drawings_current(home, list())
  expect_identical(
    path_fails(found),
    old_output(sort(c(more, "fig_1_curve.png"), method = "radix"))
  )
  expect_match(found$detail, "so no block drew it$")
})

test_that("a project with only Word files gets SKIP from the rules on the draft folder, and the drawings are still checked", {
  home <- drawing_project()
  draw_path_blocks(home)
  unlink(file.path(home, "manuscript/built"), recursive = TRUE)
  body <- paste0(
    w_par("Figure 1 shows the curve. Table 1 gives the weeks."),
    paste0(
      "<w:p><w:pPr><w:pStyle w:val=\"Heading1\"/></w:pPr><w:r><w:t>",
      c("Methods", "Discussion"),
      "</w:t></w:r></w:p>",
      collapse = ""
    ),
    "<w:p><w:pPr><w:pStyle w:val=\"Heading2\"/></w:pPr><w:r><w:t>Limitations</w:t></w:r></w:p>"
  )
  write_docx_body(home, "manuscript/manual/v001_m01_AB.docx", body)
  found <- path_findings(home)
  expect_identical(path_fails(found), character(0))
  on_drafts <- c(
    "built_layout",
    "built_outputs_current",
    "draft_current",
    "image_paths",
    "real_values_used",
    "draft_is_real",
    "built_reads_own_version"
  )
  status <- stats::setNames(found$status, found$rule)
  expect_identical(
    status[on_drafts],
    stats::setNames(rep("SKIP", length(on_drafts)), on_drafts)
  )
  expect_identical(status[["drawings_current"]], "PASS")
  change_file(home, "manuscript/blocks.R", "y = surv", "y = 1 - surv")
  expect_identical(
    path_fails(path_findings(home)),
    old_output(c("data_behind_figures.xlsx", "fig_1_curve.png"))
  )
})

scenario_file <- function(name) {
  return(paste0("results/v001/", name, "/blocks.qs2"))
}

# The line of a draft that reads the values of the scenario `name`.
read_scenario <- function(name) {
  return(paste0(
    "x <- writeit::read_blocks(path = \"../../../../",
    scenario_file(name),
    "\", blocks_file = \"../../../blocks.R\")"
  ))
}

# The project of the article with values in the folders null (fake) and real of v001,
# as `folders` names them, and a rendered draft. A chunk without output runs the lines
# `code`, and render_built() gets the values of `given`. No text shows fake values.
scenario_project <- function(folders, code, given, env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  write_path_sources(home)
  write_path_results(home, fake = TRUE)
  make_path_blocks(home)
  top <- file.path(home, "results/v001/blocks.qs2")
  values <- qs2::qs_read(top)
  unlink(top)
  for (f in folders) {
    dir.create(file.path(home, "results/v001", f))
    stamp <- attr(values, "writeit_blocks")
    stamp$fake <- f != "real"
    stamp$results_file <- "../results.qs2"
    write_blocks(values, file.path(home, scenario_file(f)), stamp)
  }
  qmd <- c(
    path_qmd[1:9],
    c("```{r}", "#| include: false", code, "```", ""),
    "A number: `r 1 + 1`."
  )
  write_lines(home, file.path(path_draft, "resources/paper.qmd"), qmd)
  dir.create(file.path(home, drawing_output))
  render_built_with(
    path_draft,
    "manuscript/blocks.R",
    scenario_file(given),
    drawing_output,
    NULL,
    home,
    NULL,
    function(file, folder) {
      status <- knitr_render(file, folder)
      # The reader sees no mark.
      md <- file.path(folder, "paper.md")
      lines <- readLines(md)
      writeLines(lines[lines != "**FAKE DATA**"], md)
      return(status)
    }
  )
  return(home)
}

fake_rows <- function(home, rule) {
  found <- rule(home, checkit::default_scope(home))
  return(paste(found$status, found$path, recycle0 = TRUE))
}

test_that("real_values_used fails a draft on fake values as soon as real values of its version exist, and draft_is_real warns before, also when the text shows no mark", {
  home <- scenario_project("null", read_scenario("null"), "null")
  expect_identical(
    grep("FAKE", readLines(file.path(home, path_draft, "resources/paper.md"))),
    integer(0)
  )
  expect_identical(
    fake_rows(home, rule_draft_is_real),
    paste("WARN", path_draft)
  )
  expect_identical(fake_rows(home, rule_real_values_used), character(0))
  # Real values of another version do not count.
  stamp <- fake_stamp()
  real <- function(rel) {
    file <- file.path(home, rel)
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    return(write_blocks(list(), file, stamp))
  }
  real("results/v002/real/blocks.qs2")
  expect_identical(fake_rows(home, rule_real_values_used), character(0))
  for (rel in c("results/v001/real/blocks.qs2", "results/v001/blocks.qs2")) {
    real(rel)
    found <- rule_real_values_used(home, list())
    checkit::expect_rule_red("real_values_used", found)
    expect_match(found$detail, paste0(rel, " has real ones"), fixed = TRUE)
    unlink(file.path(home, rel))
  }
  # A file whose stamp nobody can read is not known to be fake.
  write_lines(home, "results/v001/real/blocks.qs2", "x")
  expect_identical(
    fake_rows(home, rule_real_values_used),
    paste("FAIL", path_draft)
  )
  # A draft on real values.
  home <- scenario_project(c("null", "real"), read_scenario("real"), "real")
  expect_identical(fake_rows(home, rule_real_values_used), character(0))
  expect_identical(fake_rows(home, rule_draft_is_real), character(0))
})

# The texts that built_reads_own_version fails in a draft whose chunk runs `code`. The
# project has fake and real values, and render_built() got the real ones, so the record
# says that the draft is real.
other_values <- function(code) {
  home <- scenario_project(c("null", "real"), code, "real")
  stopifnot(length(fake_rows(home, rule_draft_is_real)) == 0)
  found <- path_findings(home)
  found <- found[
    found$rule == "built_reads_own_version" & found$status == "FAIL",
  ]
  return(sub("^.*paper[.]qmd:[0-9]+: \"([^\"]*)\".*$", "\\1", found$detail))
}
null_values <- paste0("../../../../", scenario_file("null"))

test_that("built_reads_own_version fails fake values that another name of read_blocks() reads", {
  code <- c(
    "f <- writeit::read_blocks",
    sub("writeit::read_blocks", "f", read_scenario("null"))
  )
  expect_identical(other_values(code), null_values)
})

test_that("built_reads_own_version fails fake values that qs2::qs_read() reads", {
  code <- paste0("x <- qs2::qs_read(\"", null_values, "\")")
  expect_identical(other_values(code), null_values)
})

test_that("built_reads_own_version fails a results.qs2", {
  file <- "../../../../results/v001/results.qs2"
  code <- paste0("x <- qs2::qs_read(\"", file, "\")")
  expect_identical(other_values(code), file)
})

test_that("built_reads_own_version fails a part of a path in a file.path()", {
  code <- "x <- file.path(\"..\", \"blocks.qs2\")"
  expect_identical(other_values(code), "blocks.qs2")
})

test_that("built_reads_own_version fails the values of another version", {
  file <- "../../../../results/v002/real/blocks.qs2"
  expect_identical(other_values(paste0("x <- \"", file, "\"")), file)
})

test_that("built_reads_own_version passes the recorded file, whatever function reads it", {
  own <- paste0("../../../../", scenario_file("real"))
  code <- c(read_scenario("real"), paste0("y <- qs2::qs_read(\"", own, "\")"))
  expect_identical(other_values(code), character(0))
})

test_that("a draft without a record gives SKIP, and one with the record of an older writeit counts as fake", {
  home <- withr::local_tempdir()
  expect_identical(fake_rows(home, rule_real_values_used), "SKIP ")
  expect_identical(fake_rows(home, rule_draft_is_real), "SKIP ")
  home <- scenario_project("real", read_scenario("real"), "real")
  record <- file.path(home, path_draft, "resources", rendered_file)
  lines <- readLines(record)
  expect_identical(
    lines[4:5],
    c("values\tresults/v001/real/blocks.qs2", "fake\tFALSE")
  )
  writeLines(lines[-(4:5)], record)
  expect_identical(
    fake_rows(home, rule_real_values_used),
    paste("FAIL", path_draft)
  )
  unlink(record)
  expect_identical(fake_rows(home, rule_real_values_used), "SKIP ")
})

test_that("draft_current fails a draft with the record of an older writeit, and names the record", {
  home <- drawing_project()
  draw_path_blocks(home)
  render_path_draft(home, knitr_render)
  expect_identical(nrow(rule_draft_current(home, list())), 0L)
  record <- file.path(home, path_draft, "resources", rendered_file)
  # That record held only the first two elements.
  writeLines(readLines(record)[-(4:5)], record)
  found <- rule_draft_current(home, list())
  expect_identical(path_fails(found), old_draft)
  expect_match(
    found$detail,
    "an older writeit::render_built() wrote it",
    fixed = TRUE
  )
})
