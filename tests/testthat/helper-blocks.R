# Fixtures of the blocks contract: a results file, a blocks file blocks.R and
# the stamped values blocks.qs2.

# A valid stamp that no file was compared with, for a test that needs only a
# values file.
fake_stamp <- function(...) {
  stamp <- list(
    schema = 1L,
    results_md5 = "00112233445566778899aabbccddeeff",
    code_md5 = "ffeeddccbbaa99887766554433221100",
    version = "v001",
    scenario = NULL,
    sim = NULL,
    fake = FALSE
  )
  return(utils::modifyList(stamp, list(...), keep.null = TRUE))
}

# Writes the results object `x` with a manifest to `file`. `...` are the
# elements of manifest_extra.
write_test_results <- function(file, x = list(), ...) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  return(write_results(
    x,
    file,
    version = "v001",
    source_md5 = c(run.R = "ffeeddccbbaa99887766554433221100"),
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
  return(write_blocks(values, path, blocks_stamp(results, blocks_file)))
}

# The values `x` without their stamp.
bare_values <- function(x) {
  attr(x, "writeit_blocks") <- NULL
  return(x)
}
