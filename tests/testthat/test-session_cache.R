# cached_read(): the session keeps the files of txt(), and never gives an old value.

# A project with one block, in a new folder. `txt_of()` gives its number.
cache_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  write_test_results(
    file.path(home, "results.qs2"),
    list(a = data.frame(est = 1.25, lo = 1, hi = 2))
  )
  write_lines(
    home,
    "blocks.R",
    "blocks <- list(a = writeit::block(function(r) return(r$a), \"own\"))"
  )
  write_lines(
    home,
    "formatters.R",
    "own <- function(x) return(sprintf(\"%.1f\", x$est))"
  )
  cache_make(home)
  return(home)
}

cache_make <- function(home) {
  at <- function(f) return(file.path(home, f))
  return(make_blocks(
    at("results.qs2"),
    at("blocks.R"),
    at("blocks.qs2"),
    home = home
  ))
}

txt_of <- function(home) {
  return(txt(
    "a",
    path = file.path(home, "blocks.qs2"),
    blocks_file = file.path(home, "blocks.R")
  ))
}

test_that("a second txt() parses no file and reads no values again", {
  home <- cache_project()
  first <- txt_of(home)
  reads <- 0
  counted <- function(fn) {
    force(fn)
    return(function(x) {
      reads <<- reads + 1
      return(fn(x))
    })
  }
  # The session calls is_copied_value() on each value that it reads.
  testthat::local_mocked_bindings(
    parse_kept = counted(parse_kept),
    is_copied_value = counted(is_copied_value)
  )
  expect_identical(txt_of(home), first)
  expect_identical(reads, 0)
})

test_that("a changed formatters.R, blocks.R, blocks file and results file never give an old value", {
  home <- cache_project()
  at <- function(f) return(file.path(home, f))
  # Each file keeps its size and gets its old time, so only the bytes tell.
  rewrite <- function(f, write) {
    time <- file.mtime(at(f))
    write()
    Sys.setFileTime(at(f), time)
  }
  expect_identical(txt_of(home), "1.2")
  rewrite("formatters.R", function() {
    change_file(home, "formatters.R", "%.1f", "%.2f")
  })
  expect_identical(txt_of(home), "1.25")
  rewrite("formatters.R", function() {
    change_file(home, "formatters.R", "%.2f", "%.1f")
  })
  expect_identical(txt_of(home), "1.2")
  rewrite("blocks.R", function() {
    change_file(home, "blocks.R", "\"own\"", "\"ci\" ")
  })
  expect_identical(txt_of(home), "1.25 (95% CI 1.00 to 2.00)")
  rewrite("blocks.R", function() {
    change_file(home, "blocks.R", "return(r$a)", "return(r$b)")
  })
  expect_error(txt_of(home), "the code of the values in", fixed = TRUE)
  rewrite("blocks.R", function() {
    change_file(home, "blocks.R", "return(r$b)", "return(r$a)")
  })
  write_test_results(
    at("results.qs2"),
    list(a = data.frame(est = 3.25, lo = 1, hi = 4))
  )
  expect_error(txt_of(home), "the values do not come from", fixed = TRUE)
  rewrite("blocks.qs2", function() cache_make(home))
  expect_identical(txt_of(home), "3.25 (95% CI 1.00 to 4.00)")
})

test_that("cached_read() keeps no value of a file that changes during the read", {
  file <- withr::local_tempfile(lines = "one")
  value <- cached_read("test", file, function() {
    text <- readLines(file)
    writeLines("two", file)
    return(text)
  })
  expect_identical(value, "one")
  writeLines("one", file)
  expect_identical(cached_read("test", file, function() return("read")), "read")
})

test_that("a change in place of a data.table does not reach the next read, and is_copied_value() tells which values can change", {
  skip_if_not_installed("data.table")
  home <- cache_project()
  path <- file.path(home, "blocks.qs2")
  values <- read_blocks(path, file.path(home, "blocks.R"))
  values$a <- data.table::data.table(est = 1.25, lo = 1, hi = 2)
  write_blocks(values, path, attr(values, "writeit_blocks"))
  first <- read_blocks(path, file.path(home, "blocks.R"))
  data.table::set(first$a, j = "est", value = 9)
  expect_identical(txt_of(home), "1.2")
  expect_true(is_copied_value(list(a = data.frame(x = factor("a")), b = NULL)))
  bad <- list(
    list(data.table::data.table(a = 1)),
    list(list(new.env())),
    list(function(x) x),
    structure(1, e = globalenv())
  )
  for (x in bad) {
    expect_false(is_copied_value(x))
  }
})
