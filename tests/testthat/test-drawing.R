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
  write_lines(home, file.path(path_draft, "resources/manuscript.qmd"), fake_qmd)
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
    c(
      "word_pages SKIP",
      "word_pages_font SKIP",
      "draft_is_real WARN",
      "pointers_kept SKIP"
    )
  )
  # Real values.
  write_path_results(home)
  make_path_blocks(home)
  draw_path_blocks(home)
  expect_identical(drawing_files(home), sub("fake_data_", "", fake_names))
  fails <- path_fails(path_findings(home))
  expect_true(paste("real_values_used", path_draft) %in% fails)
  # The new render has the real image, and no copy with the prefix.
  write_lines(home, file.path(path_draft, "resources/manuscript.qmd"), path_qmd)
  build_path_draft(home, render = knitr_render)
  expect_false(any(startsWith(
    top_files(file.path(home, path_draft)),
    "fake_data_"
  )))
  found <- path_findings(home)
  expect_identical(
    found$rule[found$status != "PASS"],
    c("word_pages", "word_pages_font", "pointers_kept")
  )
  checkit::expect_rule_green("draft_is_real", found)
  checkit::expect_rule_green("real_values_used", found)
})

test_that("drawings_current fails a numbered file of the output folder that no block names, with and without the prefix", {
  home <- drawing_project()
  draw_path_blocks(home)
  expect_identical(nrow(rule_drawings_current(home, list())), 0L)
  more <- c(
    "fake_data_data_behind_figures.xlsx",
    "fake_data_fig_1_curve.png",
    "fake_data_tab_3_x.csv",
    "fake_data_tables.xlsx",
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
    old_output(sort(
      c(more, "data_behind_figures.xlsx", "fig_1_curve.png", "tables.xlsx"),
      method = "radix"
    ))
  )
  expect_match(found$detail, "so no block drew it$")
})

test_that("drawings_current fails the workbook of a removed table when the record of draw_blocks() is lost, also of fake values", {
  curve <- grep("  curve = ", path_blocks, fixed = TRUE)
  weekly <- grep("  weekly = ", path_blocks, fixed = TRUE)
  # The table is the only drawing.
  lines <- path_blocks[-(curve:(weekly - 1))]
  for (fake in c(FALSE, TRUE)) {
    home <- withr::local_tempdir()
    write_path_sources(home)
    write_lines(home, "manuscript/blocks.R", lines)
    write_path_results(home, fake = fake)
    make_path_blocks(home)
    book <- value_file("tables.xlsx", fake)
    expect_identical(basename(draw_path_blocks(home)), book)
    unlink(file.path(home, "results/v001/output.drawn.tsv"))
    without <- lines[!grepl("table_sheet", lines, fixed = TRUE)]
    without <- sub(
      "format = \"weekly\",",
      "format = \"weekly\"",
      without,
      fixed = TRUE
    )
    write_lines(home, "manuscript/blocks.R", without)
    make_path_blocks(home)
    expect_identical(draw_path_blocks(home), character(0))
    expect_identical(
      path_fails(rule_drawings_current(home, list())),
      old_output(book),
      info = book
    )
  }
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
    path_qmd[1:7],
    c("```{r}", "#| include: false", code, "```", ""),
    "A number: `r 1 + 1`."
  )
  write_lines(home, file.path(path_draft, "resources/manuscript.qmd"), qmd)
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
      md <- file.path(folder, "manuscript.md")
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
    grep(
      "FAKE",
      readLines(file.path(home, path_draft, "resources/manuscript.md"))
    ),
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
  return(sub(
    "^.*manuscript[.]qmd:[0-9]+: \"([^\"]*)\".*$",
    "\\1",
    found$detail
  ))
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

test_that("a draft without a record gives SKIP, and one with the record of an older writeit fails", {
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

# The background of the drawings ----------------------------------------------------

# The chunks of the PNG with the bytes `bytes`, a list named by type. A PNG can have more
# than one IDAT.
png_chunks <- function(bytes) {
  at <- 9
  out <- list()
  while (at < length(bytes)) {
    size <- sum(as.integer(bytes[at:(at + 3)]) * 256^(3:0))
    type <- rawToChar(bytes[(at + 4):(at + 7)])
    out <- c(out, stats::setNames(list(bytes[at + 7 + seq_len(size)]), type))
    at <- at + size + 12
  }
  return(out)
}

# The first pixel of the PNG `file` as c(red, green, blue, alpha), each from 0 to 255. It
# reads each colour type with at most 8 bits for a sample: 0 grey, 2 RGB, 3 palette, 4 grey
# with alpha and 6 RGB with alpha. The device of Windows writes a palette. No filter of a
# PNG changes the first pixel.
first_pixel <- function(file) {
  chunks <- png_chunks(readBin(file, "raw", file.size(file)))
  depth <- as.integer(chunks$IHDR[9])
  type <- as.integer(chunks$IHDR[10])
  stopifnot(depth %in% c(1, 2, 4, 8), type %in% c(0, 2, 3, 4, 6))
  data <- memDecompress(unlist(unname(chunks[names(chunks) == "IDAT"])), "gzip")
  # Byte 1 is the filter. A sample of fewer than 8 bits is in the first bits of byte 2.
  size <- c("0" = 1, "2" = 3, "3" = 1, "4" = 2, "6" = 4)[[as.character(type)]]
  sample <- as.integer(data[1 + seq_len(size)]) %/% 2^(8 - depth)
  clear <- as.integer(chunks$tRNS)
  if (type == 3) {
    alpha <- if (sample < length(clear)) clear[sample + 1] else 255
    return(c(as.integer(chunks$PLTE)[3 * sample + 1:3], alpha))
  }
  value <- sample * 255 / (2^depth - 1)
  if (type %in% c(4, 6)) {
    return(c(rep_len(value[-size], 3), value[size]))
  }
  # tRNS holds one colour that is transparent, with 2 bytes for each sample.
  hidden <- length(clear) > 0 && all(clear[c(FALSE, TRUE)] == sample)
  return(c(rep_len(value, 3), if (hidden) 0 else 255))
}

# Writes a PNG of 1 pixel with the bytes `pixel`. `...` are chunks between IHDR and IDAT, as
# integers. The check sums are 0, because first_pixel() does not read them.
write_pixel <- function(type, depth, pixel, ...) {
  chunk <- function(name, data) {
    size <- as.raw(c(0, 0, length(data) %/% 256, length(data) %% 256))
    return(c(size, charToRaw(name), as.raw(data), raw(4)))
  }
  more <- list(...)
  file <- withr::local_tempfile(fileext = ".png", .local_envir = parent.frame())
  writeBin(
    c(
      as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)),
      chunk("IHDR", c(0, 0, 0, 1, 0, 0, 0, 1, depth, type, 0, 0, 0)),
      unlist(Map(chunk, names(more), more), use.names = FALSE),
      chunk("IDAT", as.integer(memCompress(as.raw(c(0, pixel)), "gzip"))),
      chunk("IEND", integer(0))
    ),
    file
  )
  return(file)
}

test_that("first_pixel() reads grey, RGB and a palette, each with and without alpha, at 8 bits or fewer", {
  expect_equal(first_pixel(write_pixel(0, 8, 51)), c(51, 51, 51, 255))
  expect_equal(first_pixel(write_pixel(0, 1, 128)), c(255, 255, 255, 255))
  expect_equal(first_pixel(write_pixel(0, 2, 64)), c(85, 85, 85, 255))
  expect_equal(first_pixel(write_pixel(0, 4, 0x3f)), c(51, 51, 51, 255))
  expect_equal(
    first_pixel(write_pixel(0, 8, 51, tRNS = c(0, 51))),
    c(51, 51, 51, 0)
  )
  expect_equal(first_pixel(write_pixel(2, 8, c(1, 2, 3))), c(1, 2, 3, 255))
  expect_equal(
    first_pixel(write_pixel(2, 8, 1:3, tRNS = c(0, 1, 0, 2, 0, 3))),
    c(1, 2, 3, 0)
  )
  colours <- c(9, 9, 9, 1, 2, 3, 7, 8, 9)
  expect_equal(
    first_pixel(write_pixel(3, 8, 1, PLTE = colours)),
    c(1, 2, 3, 255)
  )
  expect_equal(
    first_pixel(write_pixel(3, 2, 128, PLTE = colours)),
    c(7, 8, 9, 255)
  )
  expect_equal(
    first_pixel(write_pixel(3, 8, 1, PLTE = colours, tRNS = c(255, 40))),
    c(1, 2, 3, 40)
  )
  expect_equal(
    first_pixel(write_pixel(3, 8, 2, PLTE = colours, tRNS = c(255, 40))),
    c(7, 8, 9, 255)
  )
  expect_equal(first_pixel(write_pixel(4, 8, c(51, 40))), c(51, 51, 51, 40))
  expect_equal(first_pixel(write_pixel(6, 8, c(1, 2, 3, 40))), c(1, 2, 3, 40))
})

void_code <- c(
  void = "return(ggplot2::ggplot(x, ggplot2::aes(week, surv)) + ggplot2::geom_point() + ggplot2::theme_void())",
  dag = "return(writeit::plot_dag(data.frame(id = c(\"a\", \"b\"), x = c(0, 3), y = 0, label = c(\"a\", \"b\"), kind = \"main\"), data.frame(from = \"a\", to = \"b\")))"
)

test_that("a PNG has a white background under theme_void() and plot_dag(), also with fake values", {
  for (name in names(void_code)) {
    for (fake in c(FALSE, TRUE)) {
      home <- drawing_project(void_code[[name]], fake = fake)
      draw_path_blocks(home)
      file <- file.path(
        home,
        drawing_output,
        value_file("fig_1_curve.png", fake)
      )
      expect_true(all(first_pixel(file) == 255L), info = paste(name, fake))
    }
  }
})

test_that("a PDF of cairo_pdf() has a white background under theme_void()", {
  skip_without_cairo()
  home <- drawing_project(void_code[["void"]], "pdf")
  draw_path_blocks(home)
  code <- pdf_code(file.path(home, drawing_output, "fig_1_curve.pdf"))
  # White is 1 1 1 in RGB and 1 in grey. A version of cairo MAY write either, and a size
  # with decimals. The page of 7 by 5 inches is 504 by 360 points.
  white_page <- "(^|\n)(1 1 1 rg|1 g)[^\n]*\n0 0 504([.]0+)? 360([.]0+)? re f"
  expect_true(grepl(white_page, code, useBytes = TRUE))
})

test_that("a figure and a workbook of an earlier rule are old, and draw_blocks() writes them again", {
  home <- drawing_project()
  draw <- function(...) {
    return(testthat::with_mocked_bindings(draw_path_blocks(home), ...))
  }
  old <- function() return(path_fails(rule_drawings_current(home, list())))
  draw(figure_background = "transparent")
  expect_identical(old(), old_output("fig_1_curve.png"))
  draw_path_blocks(home)
  expect_identical(old(), character(0))
  draw(book_cells = "earlier")
  expect_identical(
    old(),
    old_output(c("data_behind_figures.xlsx", "tables.xlsx"))
  )
  draw_path_blocks(home)
  expect_identical(old(), character(0))
})

# Undefined values in a workbook ----------------------------------------------------

test_that("each workbook has an empty cell for NA and NaN and the text Inf and -Inf, and the blocks file keeps the raw values", {
  home <- drawing_project()
  write_lines(
    home,
    "manuscript/formatters.R",
    "weekly <- function(x) return(x)"
  )
  odd <- data.frame(week = 0:4, surv = c(NA, NaN, Inf, -Inf, 0.5))
  write_results(
    list(
      slope = data.frame(est = 1, lo = 0, hi = 2),
      curve = odd,
      weekly = odd
    ),
    file.path(home, "results/v001/results.qs2"),
    version = "v001",
    source_md5 = c(
      "R/run.R" = unname(tools::md5sum(file.path(home, "R/run.R")))
    )
  )
  make_path_blocks(home)
  suppressWarnings(draw_path_blocks(home))
  for (book in c("data_behind_figures.xlsx", "tables.xlsx")) {
    folder <- withr::local_tempdir()
    zip::unzip(file.path(home, drawing_output, book), exdir = folder)
    part <- function(x) {
      return(paste(
        readLines(file.path(folder, "xl", x), warn = FALSE),
        collapse = ""
      ))
    }
    sheet <- xml2::read_xml(part("worksheets/sheet1.xml"))
    shared <- xml2::xml_text(xml2::xml_find_all(
      xml2::read_xml(part("sharedStrings.xml")),
      "//*[local-name()='si']"
    ))
    cell <- function(ref) {
      node <- xml2::xml_find_first(
        sheet,
        paste0("//*[local-name()='c'][@r='", ref, "']")
      )
      text <- xml2::xml_text(node)
      type <- xml2::xml_attr(node, "t")
      return(if (type %in% "s") shared[as.integer(text) + 1] else text)
    }
    got <- vapply(paste0("B", 2:6), cell, character(1), USE.NAMES = FALSE)
    got[got %in% ""] <- NA
    expect_identical(got, c(NA, NA, "Inf", "-Inf", "0.5"), info = book)
  }
  values <- qs2::qs_read(file.path(home, "results/v001/blocks.qs2"))
  expect_identical(values$curve$surv, odd$surv)
})

test_that("the blocks file keeps NaN, Inf and -Inf", {
  home <- withr::local_tempdir()
  odd <- data.frame(surv = c(NA, NaN, Inf, -Inf, 0.5))
  path <- file.path(home, "blocks.qs2")
  write_blocks(list(curve = odd), path, fake_stamp())
  expect_identical(qs2::qs_read(path)$curve$surv, c(NA, NaN, Inf, -Inf, 0.5))
})

test_that("draw_blocks() gives both workbooks a frozen header", {
  home <- drawing_project()
  draw_path_blocks(home)
  for (book in c("data_behind_figures.xlsx", "tables.xlsx")) {
    folder <- withr::local_tempdir()
    zip::unzip(file.path(home, drawing_output, book), exdir = folder)
    sheet <- xml2::xml_ns_strip(xml2::read_xml(file.path(
      folder,
      "xl/worksheets/sheet1.xml"
    )))
    pane <- xml2::xml_find_first(sheet, "//pane")
    expect_identical(xml2::xml_attr(pane, "state"), "frozen", info = book)
  }
})
