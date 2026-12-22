core_names <- c(
  "writer",
  "r_version",
  "packages",
  "run_date",
  "version",
  "source_md5",
  "data_files"
)

# A results object with no manifest, and the arguments of a call that
# writes it.
plain_results <- function() {
  return(list(
    estimates = data.frame(term = c("a", "b"), estimate = c(0.1, 0.2)),
    extra = list(note = "synthetic")
  ))
}
good_md5 <- c(run.R = "ffeeddccbbaa99887766554433221100")

# A path in an empty folder that is removed when the calling test ends.
local_results_path <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  return(file.path(dir, "results.qs2"))
}

# TRUE when the folder of `path` holds no file, so neither `path` nor a
# temporary file exists.
no_file_written <- function(path) {
  return(
    !file.exists(path) &&
      length(list.files(dirname(path), all.files = TRUE, no.. = TRUE)) == 0
  )
}

test_that("write_results stops when x is not a list or is a data.frame", {
  path <- local_results_path()
  for (x in list(NULL, 1, "a", data.frame(a = 1))) {
    expect_error(
      write_results(x, path, "v01", good_md5),
      "x MUST be a list and not a data.frame.",
      fixed = TRUE
    )
    expect_true(no_file_written(path))
  }
})

test_that("write_results stops when x already holds a manifest", {
  path <- local_results_path()
  x <- plain_results()
  x$manifest <- list(version = "v00")
  expect_error(
    write_results(x, path, "v01", good_md5),
    "x MUST NOT hold an element `manifest`. write_results() adds it.",
    fixed = TRUE
  )
  expect_true(no_file_written(path))
})

test_that("write_results stops when manifest_extra is not a named list", {
  path <- local_results_path()
  bad <- list(
    "a",
    c(n_rows_data = 1L),
    data.frame(n_rows_data = 1L),
    list(1L),
    list(n_rows_data = 1L, 2L),
    list(n_rows_data = 1L, n_rows_data = 2L),
    stats::setNames(list(1L), NA_character_)
  )
  for (extra in bad) {
    expect_error(
      write_results(
        plain_results(),
        path,
        "v01",
        good_md5,
        manifest_extra = extra
      ),
      "manifest_extra MUST be a list with a unique, non-empty name for each element.",
      fixed = TRUE
    )
    expect_true(no_file_written(path))
  }
})

test_that("write_results stops when manifest_extra uses a core name", {
  path <- local_results_path()
  for (name in core_names) {
    extra <- stats::setNames(list("x"), name)
    expect_error(
      write_results(
        plain_results(),
        path,
        "v01",
        good_md5,
        manifest_extra = extra
      ),
      paste0(
        "manifest_extra MUST NOT use a core name of the manifest: ",
        name,
        "."
      ),
      fixed = TRUE,
      info = name
    )
    expect_true(no_file_written(path), info = name)
  }
})

test_that("write_results stops on a FAIL of check_results and names each FAIL detail", {
  path <- local_results_path()
  x <- plain_results()
  x$fn <- function() return(1)
  expect_error(
    write_results(x, path, "v01", c(run.R = "not an md5")),
    paste0(
      "x fails check_results(), so write_results() wrote no file:\n",
      "- allowed_objects: not allowed: x$fn (class function): convert it to a data.frame or a plain list\n",
      "- manifest_source: manifest$source_md5 is not a named character vector of md5 values, ",
      "each a string of 32 lower-case hex digits"
    ),
    fixed = TRUE
  )
  expect_true(no_file_written(path))
})

test_that("write_results writes the manifest in order, and the file passes check_results", {
  path <- local_results_path()
  data_files <- data.frame(file = "main/d.csv", size = 120, mtime = 1.8e9)
  extra <- list(n_rows_data = 40L, note = "synthetic")
  expect_invisible(
    out <- write_results(
      plain_results(),
      path,
      "v01",
      good_md5,
      data_files = data_files,
      packages = c(qs2 = "0.4.0"),
      manifest_extra = extra
    )
  )
  expect_identical(out, path)
  expect_identical(
    list.files(dirname(path), all.files = TRUE, no.. = TRUE),
    "results.qs2"
  )

  y <- qs2::qs_read(path)
  expect_identical(names(y), c(names(plain_results()), "manifest"))
  expect_identical(y[names(plain_results())], plain_results())
  m <- y$manifest
  expect_identical(names(m), c(core_names, "n_rows_data", "note"))
  expect_identical(
    m$writer,
    list(
      package = "writeit",
      version = as.character(utils::packageVersion("writeit"))
    )
  )
  expect_identical(m$r_version, R.version.string)
  expect_identical(m$packages, c(qs2 = "0.4.0"))
  expect_identical(m$run_date, as.character(Sys.Date()))
  expect_identical(m$version, "v01")
  expect_identical(m$source_md5, good_md5)
  expect_identical(m$data_files, data_files)
  expect_identical(m$n_rows_data, 40L)
  expect_identical(m$note, "synthetic")

  found <- check_results(y)
  expect_identical(found$status, c(rep("PASS", 5), "SKIP"))
})

test_that("write_results with data_files = NULL gives no data_files element", {
  path <- local_results_path()
  write_results(plain_results(), path, "v01", good_md5)
  m <- qs2::qs_read(path)$manifest
  expect_identical(names(m), setdiff(core_names, "data_files"))
  expect_false("data_files" %in% names(m))
  expect_identical(
    check_results(qs2::qs_read(path))$status,
    c(rep("PASS", 5), "SKIP")
  )
})

test_that("session_packages gives a sorted named character vector that holds qs2", {
  p <- session_packages()
  expect_type(p, "character")
  expect_identical(names(p), sort(names(p)))
  expect_identical(unname(p["qs2"]), as.character(utils::packageVersion("qs2")))
  expect_false("base" %in% names(p))
  # The default of `packages` is session_packages().
  path <- local_results_path()
  write_results(plain_results(), path, "v01", good_md5)
  expect_identical(qs2::qs_read(path)$manifest$packages, session_packages())
})

test_that("write_results stops when the rename fails, and leaves neither the file nor a temporary file", {
  path <- local_results_path()
  from <- NULL
  testthat::local_mocked_bindings(rename_file = function(from_path, to) {
    from <<- from_path
    return(FALSE)
  })
  # The message holds the random name of the temporary file, so the test
  # takes that name from the mock and then compares the whole message.
  err <- expect_error(write_results(plain_results(), path, "v01", good_md5))
  expect_identical(
    conditionMessage(err),
    paste0("write_results() could not rename ", from, " to ", path, ".")
  )
  expect_identical(dirname(from), dirname(path))
  expect_false(file.exists(path))
  expect_identical(
    list.files(
      dirname(path),
      pattern = paste0("^\\.", basename(path), "-.*\\.tmp$"),
      all.files = TRUE
    ),
    character(0)
  )
})

test_that("write_results creates the folder of its path, and no folder when check_results() fails", {
  home <- withr::local_tempdir()
  path <- file.path(home, "results", "v001", "results.qs2")
  md5 <- c(run.R = "ffeeddccbbaa99887766554433221100")
  expect_error(
    write_results(list(f = mean), path, version = "v001", source_md5 = md5),
    "wrote no file"
  )
  expect_identical(list.files(home), character(0))
  expect_no_error(
    write_results(list(a = 1), path, version = "v001", source_md5 = md5)
  )
  expect_true(file.exists(path))
})
