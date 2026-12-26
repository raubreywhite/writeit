# A whole project, as the article "Set up the files of a manuscript" writes it: the files of its
# author, its results, blocks, drawings and draft, and what check_all() finds in it.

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
  "    table = writeit::table_sheet(\"tab_1_weekly\")",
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

# The file that the article "Set up the files of a manuscript" shows, and its bibliography.
example_lines <- function(name) {
  return(readLines(
    system.file("example", name, package = "writeit", mustWork = TRUE),
    encoding = "UTF-8"
  ))
}
path_qmd <- example_lines("manuscript.qmd")

# Writes the source of the draft `folder` of `home`: the example and its bibliography.
write_path_draft <- function(home, folder = path_draft) {
  resources <- file.path(folder, "resources")
  write_lines(home, file.path(resources, "manuscript.qmd"), path_qmd)
  write_lines(
    home,
    file.path(resources, "references.bib"),
    example_lines("references.bib")
  )
  return(invisible(home))
}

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
  write_path_draft(home)
  return(invisible(home))
}

# The results of the project, with the slope `est`. `...` are manifest fields.
write_path_results <- function(home, est = 0.44, version = "v001", ...) {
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
    ),
    manifest_extra = list(...)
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
  # Quarto writes the title of the YAML header as the first heading.
  header <- seq_len(which(lines == "---")[2])
  title <- grep("^title: ", lines[header], value = TRUE)
  title <- sub("^title: ", "# ", title)
  writeLines(c(title, lines[-header]), md)
  docx <- sub("\\.md$", ".docx", md)
  if (has_pandoc()) {
    # The .docx then holds the images, as Quarto writes them.
    rmarkdown::pandoc_convert(
      normalizePath(md),
      to = "docx",
      output = docx,
      wd = "."
    )
  } else {
    write_docx_body(".", docx, w_par("A paper."))
  }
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

# TRUE when the rules on the pages can read the draft: knitr_render() writes a .docx without
# finish_docx(), so its pages are not those of a draft.
path_has_pages <- function() {
  return(
    identical(path_render(), quarto_render) &&
      all(nzchar(Sys.which(page_programs)))
  )
}

# The findings of check_all() on `home`. Without `pages`, no program reads the pages, because
# most of the tests render with knitr_render().
path_findings <- function(home, pages = FALSE) {
  if (!pages) {
    testthat::local_mocked_bindings(page_programs = "no_such_program")
  }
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

# "drawings_current" on the file `file` of the output folder.
old_output <- function(file) {
  return(paste0("drawings_current results/v001/output/", file))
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

# A valid PNG `rel` of `home` with one colour.
write_image <- function(home, rel, colour = "red") {
  file <- file.path(home, rel)
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  grDevices::png(file, width = 40, height = 40)
  grid::grid.rect(gp = grid::gpar(fill = colour))
  grDevices::dev.off()
  return(invisible(file))
}

# A test that draws a PDF needs a computer that can open cairo_pdf().
skip_without_cairo <- function() {
  file <- withr::local_tempfile(fileext = ".pdf")
  can <- tryCatch(
    {
      pdf_device(file, 2, 2)
      grDevices::dev.off()
      TRUE
    },
    error = function(e) return(FALSE)
  )
  return(testthat::skip_if_not(can, "R cannot open cairo_pdf()"))
}
