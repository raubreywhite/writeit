# The selection helpers of D4: newest_label(), analysis_of() and
# fill_template().

test_that("newest_label gives the last label in radix order of the matching entries, and NA without a match", {
  home <- withr::local_tempdir()
  for (d in c("v001_m02", "v002_m01", "v010_m01", "notes", "V100_m01")) {
    dir.create(file.path(home, "manuscript", "built", d), recursive = TRUE)
  }
  pattern <- "^(v[0-9]{3}_m[0-9]{2})$"
  expect_identical(newest_label(home, "manuscript/built/*", pattern), "v010_m01")
  file.create(file.path(home, c("v01_run.R", "v02_run.R", "v02_run.txt")))
  expect_identical(
    newest_label(home, "v*_run.R", "^(v[0-9]{2})_run\\.R$"),
    "v02"
  )
  expect_identical(newest_label(home, "results/*", pattern), NA_character_)
  expect_identical(
    newest_label(home, "manuscript/built/*", "^(x[0-9])$"),
    NA_character_
  )
})

test_that("analysis_of gives capture group 1, and NA for no match and for NA", {
  pattern <- "^(v[0-9]{3})_m[0-9]{2}$"
  expect_identical(analysis_of("v001_m02", pattern), "v001")
  expect_identical(analysis_of("v02", "^(v[0-9]{2})$"), "v02")
  expect_identical(analysis_of("v001", pattern), NA_character_)
  expect_identical(analysis_of(NA_character_, pattern), NA_character_)
})

test_that("fill_template fills {version} and {analysis}, and leaves {analysis} without an analysis", {
  expect_identical(
    fill_template("manuscript/built/{version}", "v001_m01"),
    "manuscript/built/v001_m01"
  )
  expect_identical(
    fill_template("results/{analysis}/output/{version}", "v001_m01", "v001"),
    "results/v001/output/v001_m01"
  )
  expect_identical(
    fill_template("results/{analysis}/{version}", "v001_m01"),
    "results/{analysis}/v001_m01"
  )
  expect_identical(
    fill_template(c("{version}_functions/blocks.R", "x"), "v01"),
    c("v01_functions/blocks.R", "x")
  )
})
