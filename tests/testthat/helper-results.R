# A valid results object with a manifest. Every check_results() rule other
# than results_current passes on it. results_current gives SKIP, because
# home is NULL.
valid_results <- function() {
  return(list(
    manifest = list(
      writer = list(package = "writeit", version = "2026.12.3"),
      r_version = "R version 4.6.2 (2026-10-31)",
      packages = c(qs2 = "0.4.0"),
      run_date = "2026-12-03",
      version = "v01",
      source_md5 = c(
        "functions/cfg.R" = "00112233445566778899aabbccddeeff",
        run.R = "ffeeddccbbaa99887766554433221100"
      ),
      data_files = data.frame(file = "main/d.csv", size = 120, mtime = 1.8e9),
      n_rows_data = 40L
    ),
    estimates = data.frame(term = c("a", "b"), estimate = c(0.1, 0.2)),
    tables = list(counts = data.frame(grp = c("a", "b"), n = c(20, 20))),
    extra = list(note = "synthetic")
  ))
}

# A legacy result: a list with no manifest.
legacy_results <- function() {
  x <- valid_results()
  x$manifest <- NULL
  return(x)
}

# The detail of a manifest rule on a legacy result.
legacy_detail_text <- paste(
  "x has no manifest, so it was written before the manifest. Write it",
  "again with writeit::write_results() to check this rule"
)

# The status and the detail of the rule `rule` in the findings `found`.
status_of <- function(found, rule) {
  return(found$status[found$rule == rule])
}
detail_of <- function(found, rule) {
  return(found$detail[found$rule == rule])
}

# A folder with two source files and one data file, removed when the
# calling test ends. It returns the folder and a valid results object whose
# manifest holds the md5 of each file.
local_home <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(home, "functions"))
  dir.create(file.path(home, "main"))
  writeLines("x <- 1", file.path(home, "run.R"))
  writeLines("cfg <- 2", file.path(home, "functions", "cfg.R"))
  writeLines("a,b\n1,2", file.path(home, "main", "d.csv"))
  md5 <- function(f) return(unname(tools::md5sum(file.path(home, f))))
  x <- valid_results()
  x$manifest$source_md5 <- c(
    "functions/cfg.R" = md5("functions/cfg.R"),
    run.R = md5("run.R")
  )
  x$manifest$data_files <- data.frame(
    file = "main/d.csv",
    size = 7,
    mtime = 1.8e9,
    md5 = md5("main/d.csv")
  )
  return(list(home = home, x = x))
}
