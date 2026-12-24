# external(): a figure or a table that a person made, in block(), make_blocks(), the
# readers, draw_blocks() and the rules.

# path_blocks with a flow chart as Figure 2 and a table of a person, both without fn.
external_blocks <- c(
  path_blocks[-length(path_blocks)],
  "  ,flow = writeit::block(",
  "    figure = writeit::external(",
  "      \"fig_2_flow\", \"Drawn by hand.\", \"manuscript/images/Flow.PNG\"",
  "    )",
  "  ),",
  "  codes = writeit::block(",
  "    items = \"guide:1a\",",
  "    table = writeit::external(\"tab_2_codes\", \"Typed by a person.\")",
  "  )",
  ")"
)
external_qmd <- c(
  sub(
    "gives the weeks.",
    "gives the weeks. Figure 2 and Table 2 follow.",
    path_qmd,
    fixed = TRUE
  ),
  "",
  "![Figure 2. The flow.](../fig_2_flow.png)",
  "",
  "Table 2. The codes."
)
external_output <- "results/v001/output"

# The project of the article with the values made before the two external items came.
external_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  write_path_sources(home)
  write_path_results(home)
  make_path_blocks(home)
  write_image(home, "manuscript/images/Flow.PNG")
  write_lines(home, "manuscript/blocks.R", external_blocks)
  return(home)
}

test_that("external() returns a writeit_external, and stops on a bad name, note or file", {
  expect_identical(
    external("fig_1_flow", "By hand.", "manuscript/a/flow.PNG"),
    structure(
      list(
        name = "fig_1_flow",
        note = "By hand.",
        file = "manuscript/a/flow.PNG"
      ),
      class = "writeit_external"
    )
  )
  expect_null(external("tab_ed2_x", "By hand.")$file)
  for (name in list(
    "flow",
    "fig_1",
    "tab_0_x",
    "fig_1_X",
    "fig_1_",
    NA_character_,
    1
  )) {
    expect_error(
      external(name, "a"),
      "`name` must be one name such as",
      fixed = TRUE
    )
  }
  for (note in list("", NA_character_, c("a", "b"), 1)) {
    expect_error(
      external("fig_1_x", note),
      "`note` must be one string",
      fixed = TRUE
    )
  }
  bad <- list(
    "images/flow.png",
    "/manuscript/flow.png",
    "manuscript/../flow.png",
    "manuscript\\flow.png",
    "manuscript/flow.docx",
    "manuscript/flow",
    c("manuscript/a.png", "manuscript/b.png"),
    1
  )
  for (file in bad) {
    expect_error(
      external("fig_1_x", "a", file),
      "starts with manuscript/",
      fixed = TRUE
    )
  }
})

test_that("block() and the shape of blocks.R take an external() without fn, and no value, format, digits or drawing beside it", {
  fig <- external("fig_1_x", "By hand.")
  tab <- external("tab_1_x", "By hand.")
  expect_null(block(figure = fig, table = tab)$fn)
  fn <- function(results) return(results$x)
  # With a fn, the block has a value for the text.
  expect_identical(block(fn, "ci", figure = fig)$figure, fig)
  expect_identical(block(fn, table = tab)$table, tab)
  no_fn <- "The block has no fn, so it has no value."
  expect_error(block(), no_fn, fixed = TRUE)
  expect_error(block(figure = figure("fig_1_x", fn)), no_fn, fixed = TRUE)
  expect_error(
    block(figure = fig, table = table_sheet("tab_1_x")),
    no_fn,
    fixed = TRUE
  )
  expect_error(block(format = "ci", figure = fig), no_fn, fixed = TRUE)
  expect_error(block(digits = 2, figure = fig), no_fn, fixed = TRUE)
  expect_error(block(figure = tab), "It MUST start with fig_", fixed = TRUE)
  expect_error(block(table = fig), "It MUST start with tab_", fixed = TRUE)
  # The same without a run of the file.
  file <- withr::local_tempfile(fileext = ".R")
  fault <- function(args) {
    writeLines(paste0("blocks <- list(a = writeit::block(", args, "))"), file)
    return(blocks_shape(file)$problem)
  }
  one <- "writeit::external(\"fig_1_x\", \"By hand.\")"
  expect_identical(fault(paste0("figure = ", one)), character(0))
  for (args in c(
    "",
    "figure = writeit::figure(\"fig_1_x\", function(x) x)",
    paste0("format = \"ci\", figure = ", one),
    paste0("digits = 2, figure = ", one),
    paste0("table = writeit::table_sheet(\"tab_1_x\"), figure = ", one)
  )) {
    expect_match(fault(args), " has no fn, so it has no value", fixed = TRUE)
  }
  # The text of the file shows the whole declaration.
  expect_match(
    fault("figure = writeit::external(\"fig_1_x\", paste0(\"a\", \"b\"))"),
    "that is not a call writeit::figure()",
    fixed = TRUE
  )
})

test_that("a new block with only an external() needs no new values, and make_blocks() leaves it out", {
  home <- external_project()
  path <- file.path(home, "results/v001/blocks.qs2")
  blocks_file <- file.path(home, "manuscript/blocks.R")
  want <- c("slope", "curve", "weekly")
  expect_no_error(read_blocks(path, blocks_file))
  expect_identical(names(read_blocks(path, blocks_file)), want)
  expect_identical(
    rule_check_blocks(home, list())$status,
    character(0)
  )
  expect_error(
    txt("flow", path = path, blocks_file = blocks_file),
    "The block \"flow\" has no fn in",
    fixed = TRUE
  )
  expect_no_error(make_path_blocks(home))
  expect_identical(names(read_blocks(path, blocks_file)), want)
  # A new block with a fn does need new values.
  change_file(
    home,
    "manuscript/blocks.R",
    "  ,flow = writeit::block(",
    "  ,flow = writeit::block(function(r) r$curve, "
  )
  expect_error(
    read_blocks(path, blocks_file),
    "the names of the values are",
    fixed = TRUE
  )
})

test_that("a blocks file with only external items has an empty list of values, and draws", {
  home <- external_project()
  lines <- external_blocks[-seq_len(length(path_blocks) - 1)]
  write_lines(
    home,
    "manuscript/blocks.R",
    c("blocks <- list(", sub("  ,flow", "  flow", lines, fixed = TRUE))
  )
  make_path_blocks(home)
  draw_path_blocks(home)
  expect_identical(
    list.files(file.path(home, external_output)),
    c("fig_2_flow.png", "fig_2_flow_external.txt", "tab_2_codes_external.txt")
  )
  expect_identical(nrow(rule_drawings_current(home, list())), 0L)
})

test_that("draw_blocks() writes the note and the image, without a data sheet, and a changed image or note makes only its own files old", {
  home <- external_project()
  draw_path_blocks(home)
  at <- function(file) return(file.path(home, external_output, file))
  own <- c("fig_2_flow.png", "fig_2_flow_external.txt")
  expect_true(all(file.exists(at(c(own, "tab_2_codes_external.txt")))))
  expect_identical(readLines(at(own[2])), "Drawn by hand.")
  image <- file.path(home, "manuscript/images/Flow.PNG")
  expect_identical(tools::md5sum(at(own[1]))[[1]], tools::md5sum(image)[[1]])
  sheets <- openxlsx::getSheetNames(at("data_behind_figures.xlsx"))
  expect_identical(sheets, "fig_1_curve")
  current <- function() return(path_fails(rule_drawings_current(home, list())))
  expect_identical(current(), character(0))
  old <- list.files(file.path(home, external_output), full.names = TRUE)
  Sys.setFileTime(old, as.POSIXct("2020-01-01", tz = "UTC"))
  # Another image with the same name.
  write_image(home, "manuscript/images/Flow.PNG", "blue")
  expect_identical(current(), old_output(own))
  draw_path_blocks(home)
  expect_identical(current(), character(0))
  expect_identical(tools::md5sum(at(own[1]))[[1]], tools::md5sum(image)[[1]])
  new <- old[format(file.mtime(old), "%Y", tz = "UTC") != "2020"]
  expect_identical(basename(new), own)
  change_file(home, "manuscript/blocks.R", "Drawn by hand.", "Drawn by AB.")
  # The code of blocks.R does not draw the external item, and the change is one of it.
  expect_true(all(old_output(own) %in% current()))
  # Another drawing function makes the drawn files old, and no external item.
  blocks_file <- file.path(home, "manuscript/blocks.R")
  writeLines(
    c("draw_k <- function(x) return(x)", readLines(blocks_file)),
    blocks_file
  )
  expect_true(old_output("fig_1_curve.png") %in% current())
  expect_false(old_output("tab_2_codes_external.txt") %in% current())
  # An image that goes out of the declaration goes out of the folder.
  change_file(
    home,
    "manuscript/blocks.R",
    ", \"manuscript/images/Flow.PNG\"",
    ""
  )
  draw_path_blocks(home)
  expect_false(file.exists(at("fig_2_flow.png")))
  expect_true(file.exists(at("fig_2_flow_external.txt")))
})

test_that("draw_blocks() stops on an absent image and changes no file, and drawings_current names it", {
  home <- external_project()
  unlink(file.path(home, "manuscript/images/Flow.PNG"))
  expect_error(draw_path_blocks(home), "There is no image", fixed = TRUE)
  expect_false(dir.exists(file.path(home, external_output)))
  found <- rule_drawings_current(home, list())
  expect_identical(found$status, "FAIL")
  expect_match(
    found$detail,
    "There is no image manuscript/images/Flow.PNG",
    fixed = TRUE
  )
})

test_that("make_checklists() gives an item of only an external() the status no number, and needs no blocks file for it", {
  home <- external_project()
  lines <- readLines(file.path(home, "manuscript/blocks.R"))
  # Only the block codes keeps the item of the checklist.
  first <- grep("guide:1a", lines, fixed = TRUE)[1]
  lines[first] <- "    items = \"guide:2\""
  write_lines(home, "manuscript/blocks.R", lines)
  unlink(file.path(home, "results/v001/blocks.qs2"))
  write_lines(home, file.path(path_draft, "manuscript.md"), "x")
  status <- function() {
    return(
      make_checklists(
        path_draft,
        blocks_file = "manuscript/blocks.R",
        blocks_values = "results/v001/blocks.qs2",
        home = home,
        layout = "flat",
        rendered = FALSE
      )$Status
    )
  }
  got <- NULL
  expect_no_error(got <- status())
  expect_identical(got, "no number")
})

test_that("two blocks cannot share the name of a figure when one is an external()", {
  home <- external_project()
  change_file(home, "manuscript/blocks.R", "fig_2_flow", "fig_1_curve")
  expect_error(
    draw_path_blocks(home),
    "More than one block has the figure fig_1_curve",
    fixed = TRUE
  )
})

test_that("a project with an external figure and an external table passes check_all()", {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  home <- external_project()
  write_lines(home, file.path(path_draft, "resources/manuscript.qmd"), external_qmd)
  draw_path_blocks(home)
  checklist <- build_path_draft(home, render = knitr_render)
  # The item 1a also has the block slope, whose number is in the text.
  expect_identical(checklist$Status, "numbers found")
  found <- path_findings(home)
  # The scan of the names finds the capital letters of the image of the person.
  expect_identical(
    path_fails(found),
    "lower_case_names manuscript/images/Flow.PNG"
  )
})

test_that("display_numbering needs no data sheet for the image of an external(), and still needs one for a figure without a note", {
  home <- withr::local_tempdir()
  at <- function(file) return(file.path(external_output, file))
  for (f in c(
    "fig_1_flow.png",
    "fig_1_flow_external.txt",
    "tab_1_x.png",
    "tab_1_x_external.txt"
  )) {
    write_lines(home, at(f), "x")
  }
  rows <- function() {
    return(path_fails(rule_display_numbering(
      home,
      checkit::default_scope(home)
    )))
  }
  expect_identical(rows(), character(0))
  # render_built() copies the image of a table, and deletes an old one.
  expect_identical(
    is_output_name(c(
      "tab_1_x.png",
      "fake_data_tab_1_x.png",
      "tab_1_x.csv",
      "fake_data_x.png"
    )),
    c(TRUE, TRUE, FALSE, FALSE)
  )
  unlink(file.path(
    home,
    at(c("fig_1_flow_external.txt", "tab_1_x_external.txt"))
  ))
  expect_identical(
    rows(),
    paste("display_numbering", at(c("tab_1_x.png", "fig_1_flow.png")))
  )
})
