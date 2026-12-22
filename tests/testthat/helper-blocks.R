# Fixtures of the blocks contract: a results file, a blocks file blocks.R and
# the stamped values blocks.qs2.

# A valid stamp that no file was compared with, for a test that needs only a
# values file.
fake_stamp <- function(...) {
  stamp <- list(
    schema = 2L,
    results_md5 = "00112233445566778899aabbccddeeff",
    results_file = "results.qs2",
    code_md5 = "ffeeddccbbaa99887766554433221100",
    source_md5 = c(run.R = "0123456789abcdef0123456789abcdef"),
    run_all = FALSE,
    version = "v001",
    scenario = NULL,
    sim = NULL,
    fake = FALSE,
    manifest_extra = list()
  )
  return(utils::modifyList(stamp, list(...), keep.null = TRUE))
}

# Writes the results object `x` with a manifest to `file`. `...` are the
# elements of manifest_extra. The run script run.R of the manifest is beside `file`,
# so that folder is the `home` of make_blocks(). `own` are the lines of own.R there,
# an analysis file.
write_test_results <- function(file, x = list(), ..., own = NULL) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  run <- file.path(dirname(file), "run.R")
  if (!file.exists(run)) {
    writeLines("run_all()", run)
  }
  if (!is.null(own)) {
    writeLines(own, file.path(dirname(file), "own.R"))
  }
  files <- c(if (!is.null(own)) "own.R", "run.R")
  md5 <- unname(tools::md5sum(file.path(dirname(file), files)))
  return(write_results(
    x,
    file,
    version = "v001",
    source_md5 = stats::setNames(md5, files),
    manifest_extra = list(...)
  ))
}

# Writes `values` to `path` with the stamp of `blocks_file` and of
# results.qs2 beside `path`, which it writes when it is absent. It runs no
# block, so a test gives the values as it needs them.
write_stamped <- function(values, path, blocks_file, ...) {
  results <- file.path(dirname(path), "results.qs2")
  if (!file.exists(results)) {
    write_test_results(results, list(), ...)
  }
  return(write_blocks(values, path, blocks_stamp(results, blocks_file, path)))
}

# The values `x` without their stamp.
bare_values <- function(x) {
  attr(x, "writeit_blocks") <- NULL
  return(x)
}
