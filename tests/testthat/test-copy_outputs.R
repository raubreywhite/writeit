# copy_outputs(): the copies of the output files in a draft folder. The
# cases are the copy_outputs() cases of the tests of pbn 2026.12.20, with
# their inputs. pbn takes a version; writeit takes the folders.

out_dir <- "v01_results/real/output"
built_dir <- "manuscript/built/v01"

# Writes the lines `lines` to the file `rel` of `home`, with its folders.
write_file_lines <- function(home, rel, lines) {
  file <- file.path(home, rel)
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, file)
  return(invisible(file))
}

# The output of v01: two external items and one nonum_ file.
write_outputs <- function(home) {
  write_file_lines(home, file.path(out_dir, "fig_1_flow_external.txt"), "flow")
  write_file_lines(
    home,
    file.path(out_dir, "tab_1_cohort_external.txt"),
    "cohort"
  )
  write_file_lines(home, file.path(out_dir, "nonum_n.png"), "png")
  return(invisible(home))
}

md5_of <- function(file) {
  return(unname(tools::md5sum(file)))
}

test_that("copy_outputs copies the output, deletes a stale output name, and leaves the other files alone", {
  home <- withr::local_tempdir()
  write_outputs(home)
  write_file_lines(home, file.path(built_dir, "manuscript.qmd"), "# Paper")
  write_file_lines(home, file.path(built_dir, "notes.txt"), "notes")
  write_file_lines(home, file.path(built_dir, "fig_2_gone.png"), "old")
  write_file_lines(home, file.path(built_dir, "fig_ed1_gone.png"), "old")
  write_file_lines(home, file.path(built_dir, "nonum_n.png"), "old png")
  qmd_md5 <- md5_of(file.path(home, built_dir, "manuscript.qmd"))

  copied <- withVisible(copy_outputs(out_dir, built_dir, home = home))
  expect_false(copied$visible)
  expect_identical(
    copied$value,
    file.path(
      home,
      built_dir,
      c("fig_1_flow_external.txt", "nonum_n.png", "tab_1_cohort_external.txt")
    )
  )
  expect_identical(
    sort(list.files(file.path(home, built_dir)), method = "radix"),
    c(
      "fig_1_flow_external.txt",
      "manuscript.qmd",
      "nonum_n.png",
      "notes.txt",
      "tab_1_cohort_external.txt"
    )
  )
  for (f in c("fig_1_flow_external.txt", "nonum_n.png")) {
    expect_identical(
      md5_of(file.path(home, built_dir, f)),
      md5_of(file.path(home, out_dir, f)),
      info = f
    )
  }
  expect_identical(md5_of(file.path(home, built_dir, "manuscript.qmd")), qmd_md5)
})

test_that("copy_outputs creates the draft folder, and an empty output leaves no output name; check_output_folder stops without the folder", {
  home <- withr::local_tempdir()
  expect_error_full(
    check_output_folder(out_dir, home),
    paste0(
      "There is no output folder ",
      file.path(home, out_dir),
      ". writeit::draw_blocks() writes it. For a draft without figures and ",
      "tables, create an empty folder."
    )
  )
  write_outputs(home)
  copy_outputs(out_dir, built_dir, home = home)
  expect_identical(
    list.files(file.path(home, built_dir)),
    c("fig_1_flow_external.txt", "nonum_n.png", "tab_1_cohort_external.txt")
  )
  for (bad in list(NA_character_, "", c("a", "b"), 1)) {
    expect_error_full(
      check_output_folder(bad, home),
      "`output` must be one string, a folder."
    )
  }
  unlink(file.path(home, out_dir), recursive = TRUE)
  dir.create(file.path(home, out_dir), recursive = TRUE)
  expect_silent(check_output_folder(out_dir, home))
  expect_identical(copy_outputs(out_dir, built_dir, home = home), character(0))
  expect_identical(list.files(file.path(home, built_dir)), character(0))
})

test_that("is_output_name gives TRUE for each output name only", {
  expect_identical(
    is_output_name(c(
      "fig_1_flow.png",
      "fig_s2_x.pdf",
      "fig_ed3_x.png",
      "tables.xlsx",
      "data_behind_figures.xlsx",
      "tab_1_cohort_external.txt",
      "nonum_n.png",
      "tab_1_cohort.csv",
      "fig_0_x.png",
      "manuscript.qmd"
    )),
    c(rep(TRUE, 7), FALSE, FALSE, FALSE)
  )
})

test_that("in a project folder with a wildcard in its name, copy_outputs deletes its own stale copy, and no file of a folder that the name matches", {
  top <- withr::local_tempdir()
  home <- file.path(top, "study[1]")
  other <- file.path(top, "study1")
  for (h in c(home, other)) {
    dir.create(file.path(h, "draft"), recursive = TRUE)
    writeLines("old", file.path(h, "draft", "fig_1_old.pdf"))
  }
  dir.create(file.path(home, "output"))
  writeLines("new", file.path(home, "output", "fig_1_new.pdf"))
  copy_outputs("output", "draft", home = home)
  expect_identical(list.files(file.path(home, "draft")), "fig_1_new.pdf")
  expect_identical(list.files(file.path(other, "draft")), "fig_1_old.pdf")
})

test_that("is_lock_file() is TRUE for ~$* with an extension of Word, Excel or PowerPoint only", {
  office <- c("~$a.docx", "~$a.DOC", "sub/~$b.xlsx", "~$b.xlsm", "~$c.PPTX", "~$c.pps")
  other <- c("~$50.png", "~$a.md", "~$docx", "a~$b.docx", "a.docx", "~a.docx", "~$a.docx/b.docx")
  for (windows in c(TRUE, FALSE)) {
    expect_identical(is_lock_file(office, windows), rep(TRUE, length(office)))
    expect_identical(is_lock_file(other, windows), rep(FALSE, length(other)))
  }
  expect_identical(is_lock_file(character(0)), logical(0))
})

test_that("is_lock_file() takes a backslash as a separator on Windows only", {
  files <- c("fig_1_cost\\~$50.png", "fig_1_cost\\~$50.xlsx")
  expect_identical(is_lock_file(files, windows = TRUE), c(FALSE, TRUE))
  expect_identical(is_lock_file(files, windows = FALSE), c(FALSE, FALSE))
  expect_false(is_lock_file("~$a\\b.docx", windows = TRUE))
  expect_true(is_lock_file("~$a\\b.docx", windows = FALSE))
})

test_that("copy_outputs() copies a figure whose name starts with ~$, and no lock file", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "output"))
  for (name in c("~$50.png", "~$tables.xlsx", "tables.xlsx")) {
    writeLines("a", file.path(home, "output", name))
  }
  copy_outputs("output", "draft", home)
  expect_identical(
    sort(list.files(file.path(home, "draft"), all.files = TRUE, no.. = TRUE), method = "radix"),
    c("tables.xlsx", "~$50.png")
  )
})
