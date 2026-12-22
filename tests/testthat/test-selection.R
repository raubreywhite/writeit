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

# Expects that the project folder `name` beside the folder `other`, which the
# glob `name` matches, gives its own results only.
expect_literal_home <- function(name, other) {
  top <- withr::local_tempdir()
  home <- file.path(top, name)
  dir.create(file.path(home, "results", "v001"), recursive = TRUE)
  dir.create(file.path(top, other, "results", "v009"), recursive = TRUE)
  expect_identical(
    glob_in(home, "results/*"),
    file.path(home, "results/v001"),
    info = name
  )
  expect_identical(newest_label(home, "results/*", "^(v[0-9]{3})$"), "v001")
  return(invisible(NULL))
}

test_that("brackets in the name of the project folder are plain text, and the glob of the rule still matches", {
  expect_literal_home("study[1]", "study1")
})

test_that("* and ? in the name of the project folder are plain text", {
  # Windows allows no such name.
  skip_on_os("windows")
  expect_literal_home("a*b", "axb")
  expect_literal_home("q?", "qq")
})

test_that("relative_to() gives the path in the project folder, for a folder with and without a slash at its end, and changes no other path", {
  file <- "manuscript/built/v001_m01"
  for (home in c("/tmp/study[1]", "C:/Users/a b", "C:\\Users\\a", ".", "../x", "study+1")) {
    for (end in c("", "/", "//")) {
      path <- paste0(home, end)
      expect_identical(relative_to(paste0(home, "/", file), path), file)
      expect_identical(relative_to(paste0(home, end, "/", file), path), file)
      expect_identical(
        relative_to(paste0("in ", home, "/a.R, and ", home, "/b.R"), path),
        "in a.R, and b.R"
      )
    }
    expect_identical(relative_to(file, home), file)
  }
  expect_identical(relative_to("C:\\p\\a.R", "C:\\p\\", windows = TRUE), "a.R")
  expect_identical(relative_to("/a.R", "/"), "a.R")
  # Another folder that ends with the same letters.
  expect_identical(relative_to("../a.R", "."), "../a.R")
  expect_identical(relative_to("/old/tmp/a.R", "/tmp"), "/old/tmp/a.R")
  expect_identical(relative_to("/tmp2/a.R", "/tmp"), "/tmp2/a.R")
  expect_identical(relative_to(character(0), "/tmp"), character(0))
})

test_that("relative_to() on Windows takes a slash and a backslash as equal, and a path of Windows with \\E or \\Q", {
  homes <- c(
    "C:\\Users\\RUNNER~1\\p", "C:\\Eva\\p", "C:\\Q\\Eva\\Q", "\\\\server\\share\\p"
  )
  for (home in homes) {
    for (x in c(home, chartr("\\", "/", home))) {
      expect_identical(
        relative_to(paste0("in ", x, "/a/b.R"), home, windows = TRUE),
        "in a/b.R"
      )
    }
  }
})

test_that("relative_to() on Linux and macOS keeps a backslash, which is a character of a name", {
  relative <- function(x, path) {
    return(relative_to(x, path, windows = FALSE))
  }
  expect_identical(relative("/tmp/p/\\data.qs2", "/tmp/p"), "\\data.qs2")
  expect_identical(relative("/tmp/a/b/x.R", "/tmp/a\\b"), "/tmp/a/b/x.R")
  expect_identical(relative("/tmp/a\\b/x.R", "/tmp/a/b"), "/tmp/a\\b/x.R")
  expect_identical(relative("/tmp/a\\b/x.R", "/tmp/a\\b"), "x.R")
  expect_identical(relative("/tmp/a\\/x.R", "/tmp/a\\"), "x.R")
  expect_identical(relative("/tmp/Eva\\Eva//x.R", "/tmp/Eva\\Eva/"), "x.R")
})

test_that("glob_in() finds the files in a folder with a backslash before a bracket, as on Windows", {
  home <- file.path(withr::local_tempdir(), "[a]", "-b")
  dir.create(file.path(home, "results", "v001"), recursive = TRUE)
  # Sys.glob() of Linux reads each backslash as a quote, and that of Windows
  # reads it so before a bracket and before a minus.
  typed <- chartr("/", "\\", home)
  expect_identical(
    glob_in(typed, "results/*", windows = TRUE),
    file.path(typed, "results/v001")
  )
})

test_that("glob_in() keeps the ~ of the project folder, so a rule gives paths in the project folder", {
  # On Windows, R reads its home folder once, when it starts.
  skip_on_os("windows")
  home <- withr::local_tempdir()
  dir.create(file.path(home, "p", "results", "v001"), recursive = TRUE)
  withr::local_envvar(HOME = home)
  expect_identical(glob_in("~/p", "results/*"), "~/p/results/v001")
})
