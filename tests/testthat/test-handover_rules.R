# The rules results_contract, results_current and check_blocks (D9).

# No row of the rule `rule`: the value of a rule that passes.
handover_none <- function(rule) {
  return(data.frame(
    rule = rep(rule, 0),
    status = character(0),
    path = character(0),
    detail = character(0)
  ))
}

# The rows of the rule `rule` with the statuses `status`, the paths `path`
# and the details `detail`.
handover_expect <- function(rule, status, path, detail) {
  return(data.frame(
    rule = rep(rule, length(path)),
    status = status,
    path = path,
    detail = detail
  ))
}

# Writes the object `x` to the file `rel` of `home` with qs2. In a folder
# results/vNNN/, its manifest gets the version vNNN.
save_at <- function(home, rel, x) {
  if (grepl("^results/v[0-9]{3}/", rel) && is.list(x[["manifest"]])) {
    x$manifest$version <- basename(sub("^(results/v[0-9]{3})/.*$", "\\1", rel))
  }
  dir.create(
    dirname(file.path(home, rel)),
    recursive = TRUE,
    showWarnings = FALSE
  )
  qs2::qs_save(x, file.path(home, rel))
  return(invisible(file.path(home, rel)))
}

# Writes the lines `lines` to the file `rel` of `home`.
lines_at <- function(home, rel, lines) {
  dir.create(
    dirname(file.path(home, rel)),
    recursive = TRUE,
    showWarnings = FALSE
  )
  writeLines(lines, file.path(home, rel))
  return(invisible(file.path(home, rel)))
}

# The md5 of each file `rel` of `home`, named by `rel`.
md5_at <- function(home, rel) {
  return(stats::setNames(unname(tools::md5sum(file.path(home, rel))), rel))
}

# The findings of the checkit runner for the rule `name` with the function
# `fn`, at the level fail.
handover_findings <- function(home, name, fn) {
  sets <- withr::local_tempdir()
  writeLines(
    c("packages: {stats: 0.0.1}", paste0(name, ": fail")),
    file.path(sets, "checkit_2026_01_01.yml")
  )
  writeLines("extends: checkit_2026_01_01", file.path(home, "checkit.yml"))
  rules <- list(checkit::rule(fn = fn, pass_detail = "passes", fix = "fix it"))
  names(rules) <- name
  return(checkit::folder_findings(home, rules = rules, sets = sets))
}

# A project of the writeit layout with the label v001: the source files
# run.R and R/model.R, and results/v001/results.qs2 whose manifest holds
# their md5.
local_writeit_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  lines_at(home, "run.R", "x <- 1")
  lines_at(home, "R/model.R", "model <- function() return(2)")
  x <- valid_results()
  x$manifest$source_md5 <- md5_at(home, c("R/model.R", "run.R"))
  x$manifest$data_files <- NULL
  save_at(home, "results/v001/results.qs2", x)
  return(home)
}

# results_contract -------------------------------------------------------------

test_that("results_contract gives one FAIL row for a file with a FAIL and one for a file without a manifest", {
  home <- local_writeit_project()
  bad <- valid_results()
  bad$model <- function() return(1)
  save_at(home, "results/v001/extra/results.qs2", bad)
  save_at(home, "results/v001/results.qs2", results_without_manifest())
  found <- rule_results_contract(
    home,
    list(),
    results = c(
      "results/{version}/results.qs2",
      "results/{version}/extra/results.qs2"
    )
  )
  expect_identical(found$status, c("FAIL", "FAIL"))
  expect_identical(
    found,
    handover_expect(
      "results_contract",
      c("FAIL", "FAIL"),
      c("results/v001/extra/results.qs2", "results/v001/results.qs2"),
      c(
        paste0(
          "results/v001/extra/results.qs2: allowed_objects: not allowed: ",
          "x$model (class function): convert it to a data.frame or a plain ",
          "list"
        ),
        paste0(
          "results/v001/results.qs2: element_names: ",
          no_manifest_text,
          "; manifest_data: ",
          no_manifest_text,
          "; manifest_source: ",
          no_manifest_text
        )
      )
    )
  )
})

test_that("results_contract fails a version of the manifest that is not the label of the folder, also NA", {
  home <- local_writeit_project()
  file <- file.path(home, "results/v001/results.qs2")
  x <- qs2::qs_read(file)
  expect_identical(
    rule_results_contract(home, list()),
    handover_none("results_contract")
  )
  versions <- list(
    list("v099", "the version \"v099\""),
    list(NA_character_, "no version"),
    list(NULL, "no version")
  )
  for (v in versions) {
    x$manifest["version"] <- list(v[[1]])
    qs2::qs_save(x, file)
    expect_identical(
      rule_results_contract(home, list()),
      handover_expect(
        "results_contract",
        "FAIL",
        "results/v001/results.qs2",
        paste0(
          "results/v001/results.qs2: version: the manifest has ",
          v[[2]],
          ", and the label of the folder is v001"
        )
      )
    )
  }
})

test_that("results_contract gives no row when each rule passes, and a FAIL for a file that qs2 cannot read", {
  home <- local_writeit_project()
  expect_identical(
    rule_results_contract(home, list()),
    handover_none("results_contract")
  )
  writeLines("not qs2", file.path(home, "results/v001/results.qs2"))
  expect_identical(
    rule_results_contract(home, list()),
    handover_expect(
      "results_contract",
      "FAIL",
      "results/v001/results.qs2",
      "results/v001/results.qs2: qs2 cannot read it"
    )
  )
})

test_that("results_contract and results_current give a SKIP without a results file, and without a label", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results", "v001"), recursive = TRUE)
  dir.create(file.path(home, "results", "v002"))
  save_at(home, "results/v001/results.qs2", valid_results())
  for (rule in c("results_contract", "results_current")) {
    fn <- if (rule == "results_contract") {
      rule_results_contract
    } else {
      rule_results_current_files
    }
    found <- fn(home, list())
    expect_identical(found$status, "SKIP")
    expect_identical(
      found,
      handover_expect(rule, "SKIP", "", "no results file for v002")
    )
    expect_identical(
      fn(withr::local_tempdir(), list()),
      handover_expect(rule, "SKIP", "", "no version matches results/*")
    )
  }
})

# results_current --------------------------------------------------------------

test_that("results_current gives no row for current results, a FAIL for a changed file, and leaves the names of inert out", {
  home <- local_writeit_project()
  expect_identical(
    rule_results_current_files(home, list()),
    handover_none("results_current")
  )
  lines_at(home, "R/model.R", "model <- function() return(3)")
  failed <- handover_expect(
    "results_current",
    "FAIL",
    "results/v001/results.qs2",
    paste0(
      "results/v001/results.qs2: these files differ from their md5 in the ",
      "manifest: R/model.R"
    )
  )
  expect_identical(rule_results_current_files(home, list()), failed)
  found <- rule_results_current_files(home, list(), inert = "R/model.R")
  expect_identical(found, handover_none("results_current"))
})

test_that("results_current fails a file without a manifest, and gives a SKIP for a file that qs2 cannot read", {
  home <- local_writeit_project()
  save_at(home, "results/v001/results.qs2", results_without_manifest())
  expect_identical(
    rule_results_current_files(home, list()),
    handover_expect(
      "results_current",
      "FAIL",
      "results/v001/results.qs2",
      paste0("results/v001/results.qs2: ", no_manifest_text)
    )
  )
  writeLines("not qs2", file.path(home, "results/v001/results.qs2"))
  expect_identical(
    rule_results_current_files(home, list()),
    handover_expect(
      "results_current",
      "SKIP",
      "results/v001/results.qs2",
      "results/v001/results.qs2: qs2 cannot read it"
    )
  )
})

# check_blocks -------------------------------------------------------------------

# Writes manuscript/blocks.R of `home` with one block for each name of
# `names`.
write_blocks_file <- function(home, names) {
  return(lines_at(
    home,
    "manuscript/blocks.R",
    c(
      "blocks <- list(",
      paste0(
        "  ",
        names,
        " = writeit::block(function(results) results$estimates, \"ci\")",
        c(rep(",", length(names) - 1), "")
      ),
      ")"
    )
  ))
}

test_that("check_blocks gives a SKIP without the values file, a FAIL when the names differ, and no row when they are equal", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results", "v001"), recursive = TRUE)
  write_blocks_file(home, c("effect", "counts"))
  found <- rule_check_blocks(home, list())
  expect_identical(found$status, "SKIP")
  expect_identical(
    found,
    handover_expect(
      "check_blocks",
      "SKIP",
      "results/v001/blocks.qs2",
      "results/v001/blocks.qs2 is absent"
    )
  )
  values <- list(effect = data.frame(est = 1), counts = data.frame(n = 2))
  path <- file.path(home, "results/v001/blocks.qs2")
  blocks_file <- file.path(home, "manuscript/blocks.R")
  write_stamped(rev(values), path, blocks_file)
  expect_identical(
    rule_check_blocks(home, list()),
    handover_expect(
      "check_blocks",
      "FAIL",
      "results/v001/blocks.qs2",
      paste0(
        "results/v001/blocks.qs2: the names of the values are \"counts\", ",
        "\"effect\", and the names of the blocks of manuscript/blocks.R are ",
        "\"effect\", \"counts\". Make the values again with ",
        "writeit::make_blocks()"
      )
    )
  )
  write_stamped(values, path, blocks_file)
  expect_identical(
    rule_check_blocks(home, list()),
    handover_none("check_blocks")
  )
})

test_that("check_blocks fails a values file that read_blocks() cannot read, and a blocks file without a list blocks", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results", "v001"), recursive = TRUE)
  write_blocks_file(home, "effect")
  write_blocks(
    list(effect = data.frame(est = 1)),
    file.path(home, "results/v001/blocks.qs2"),
    fake_stamp()
  )
  expect_identical(
    rule_check_blocks(withr::local_tempdir(), list()),
    handover_expect("check_blocks", "SKIP", "", "no version matches results/*")
  )
  lines_at(home, "manuscript/blocks.R", "blocks <- c(1)")
  expect_identical(
    rule_check_blocks(home, list()),
    handover_expect(
      "check_blocks",
      "FAIL",
      "results/v001/blocks.qs2",
      paste0(
        "results/v001/blocks.qs2: manuscript/blocks.R:1: the top level of ",
        "blocks.R holds `blocks <- c(1)`. It MUST hold only assignments of a ",
        "name to function(...) or to a constant, and one blocks <- list(...). ",
        constant_text
      )
    )
  )
  writeLines("not qs2", file.path(home, "results/v001/blocks.qs2"))
  message <- tryCatch(
    qs2::qs_read(file.path(home, "results/v001/blocks.qs2")),
    error = function(e) return(conditionMessage(e))
  )
  expect_identical(
    rule_check_blocks(home, list()),
    handover_expect(
      "check_blocks",
      "FAIL",
      "results/v001/blocks.qs2",
      paste0("results/v001/blocks.qs2: ", message)
    )
  )
})

# The checkit runner -------------------------------------------------------------

test_that("the runner gives each handover rule red and green", {
  home <- local_writeit_project()
  current <- function(path, files) {
    return(rule_results_current_files(path, files))
  }
  checkit::expect_rule_green(
    "results_current",
    handover_findings(home, "results_current", current)
  )
  checkit::expect_rule_green(
    "results_contract",
    handover_findings(home, "results_contract", rule_results_contract)
  )
  write_blocks_file(home, "effect")
  write_stamped(
    list(effect = data.frame(est = 1)),
    file.path(home, "results/v001/blocks.qs2"),
    file.path(home, "manuscript/blocks.R")
  )
  checkit::expect_rule_green(
    "check_blocks",
    handover_findings(home, "check_blocks", rule_check_blocks)
  )

  lines_at(home, "R/model.R", "model <- function() return(3)")
  checkit::expect_rule_red(
    "results_current",
    handover_findings(home, "results_current", current)
  )
  bad <- valid_results()
  bad$model <- function() return(1)
  save_at(home, "results/v001/results.qs2", bad)
  checkit::expect_rule_red(
    "results_contract",
    handover_findings(home, "results_contract", rule_results_contract)
  )
  write_blocks_file(home, c("effect", "counts"))
  checkit::expect_rule_red(
    "check_blocks",
    handover_findings(home, "check_blocks", rule_check_blocks)
  )
})

# The cases of pbn ------------------------------------------------------------------

# The parity values of results_contract and results_current (D4).
pbn_results_args <- list(
  versions = "v*_run.R",
  version_pattern = "^(v[0-9]{2})_run\\.R$",
  results = c(
    "{version}_results/*/results.qs2",
    "{version}_results/*/sim_*/results.qs2"
  )
)

# results_contract and results_current with the parity values.
pbn_contract <- function(home) {
  return(do.call(
    rule_results_contract,
    c(list(home, list()), pbn_results_args)
  ))
}
pbn_current <- function(home, inert = character(0)) {
  return(do.call(
    rule_results_current_files,
    c(list(home, list()), pbn_results_args, list(inert = inert))
  ))
}

# A project of the layout of the tests of pbn: v01_run.R and the folder
# v01_functions/ with three files.
local_pbn_project <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  lines_at(home, "v01_run.R", c("source_all()", "run()"))
  lines_at(home, "v01_functions/_cfg.R", "CFG <- list(n = 1)")
  lines_at(
    home,
    "v01_functions/double_it.R",
    "double_it <- function(x) return(2 * x)"
  )
  lines_at(home, "v01_functions/get_data.R", "get_data <- function() return(1)")
  return(home)
}

# The valid results object of the tests of pbn.
pbn_valid_results <- function() {
  return(list(
    manifest = list(
      version = "v01",
      scenario = "real",
      sim = 1L,
      sims = 1L,
      data_files = data.frame(file = "main/d.csv", size = 120, mtime = 1.8e9),
      fake_real_data = FALSE,
      source_md5 = c(
        "v01_functions/_cfg.R" = "00112233445566778899aabbccddeeff",
        v01_run.R = "ffeeddccbbaa99887766554433221100"
      ),
      n_rows_data = 40L
    ),
    exclusions = data.frame(
      step = c("age 18 or more", "no missing outcome"),
      n_before = c(50, 45),
      n_excluded = c(5, 5),
      n_after = c(45, 40)
    ),
    estimates = data.frame(term = c("a", "b"), estimate = c(0.1, 0.2)),
    tables = list(counts = data.frame(grp = c("a", "b"), n = c(20, 20))),
    extra = list(note = "synthetic")
  ))
}

# The source files of `version` in `home`, the run script and each file of
# the functions folder, relative to `home`.
pbn_source <- function(home, version = "v01") {
  inner <- list.files(file.path(home, paste0(version, "_functions")))
  return(sort(
    c(
      paste0(version, "_run.R"),
      file.path(paste0(version, "_functions"), inner)
    ),
    method = "radix"
  ))
}

# Writes `version`_results/`scenario`/results.qs2 in `home` with only a
# manifest, as write_manifest_results() of the tests of pbn. Its source_md5
# is `md5`, or else the md5 of the source files on the disk now.
pbn_manifest_results <- function(home, version, scenario, md5 = NULL) {
  if (is.null(md5)) {
    md5 <- md5_at(home, pbn_source(home, version))
  }
  return(save_at(
    home,
    file.path(paste0(version, "_results"), scenario, "results.qs2"),
    list(manifest = list(version = version, source_md5 = md5))
  ))
}

test_that("pbn check_project: results_contract passes a valid results file, a file that fails exclusions_table and a file without a scenario", {
  home <- local_pbn_project()
  expect_identical(
    pbn_contract(home),
    handover_expect("results_contract", "SKIP", "", "no results file for v01")
  )
  save_at(home, "v01_results/real/results.qs2", pbn_valid_results())
  expect_identical(pbn_contract(home), handover_none("results_contract"))
  # exclusions_table and the scenario of the manifest are pbn's checks
  # (D9), so writeit gives no row.
  x <- pbn_valid_results()
  x$exclusions$n_after[2] <- 41
  save_at(home, "v01_results/real/results.qs2", x)
  expect_identical(pbn_contract(home), handover_none("results_contract"))
  x <- pbn_valid_results()
  x$manifest$scenario <- NULL
  save_at(home, "v01_results/real/results.qs2", x)
  expect_identical(pbn_contract(home), handover_none("results_contract"))
})

test_that("pbn check_project: results_contract reads no results file directly in vNN_results/, and checks the file of each simulation", {
  home <- local_pbn_project()
  save_at(home, "v01_results/results.qs2", pbn_valid_results())
  expect_identical(
    pbn_contract(home),
    handover_expect("results_contract", "SKIP", "", "no results file for v01")
  )
  x <- pbn_valid_results()
  x$manifest$scenario <- "null"
  x$manifest$data_files <- NULL
  x$manifest$fake_md5 <- "fedcba9876543210fedcba9876543210"
  x$manifest$sim <- 2L
  x$manifest$sims <- 3L
  x$model <- function() return(1)
  save_at(home, "v01_results/null/sim_0002/results.qs2", x)
  expect_identical(
    pbn_contract(home),
    handover_expect(
      "results_contract",
      "FAIL",
      "v01_results/null/sim_0002/results.qs2",
      paste0(
        "v01_results/null/sim_0002/results.qs2: allowed_objects: not ",
        "allowed: x$model (class function): convert it to a data.frame or a ",
        "plain list"
      )
    )
  )
})

test_that("pbn 2026-11-28: results_current passes current results, also beside a file that qs2 cannot read", {
  home <- local_pbn_project()
  expect_identical(
    pbn_current(home),
    handover_expect("results_current", "SKIP", "", "no results file for v01")
  )
  pbn_manifest_results(home, "v01", "real")
  pbn_manifest_results(home, "v01", "known")
  writeLines(
    "not qs2",
    file.path(home, "v01_results", "real", "results_gitexclude.qs2")
  )
  expect_identical(pbn_current(home), handover_none("results_current"))
})

test_that("pbn 2026-11-28: results_current fails results whose manifest differs from the code on the disk now", {
  home <- local_pbn_project()
  pbn_manifest_results(home, "v01", "real")
  pbn_manifest_results(home, "v01", "known")
  lines_at(
    home,
    "v01_functions/double_it.R",
    "double_it <- function(x) return(3 * x)"
  )
  lines_at(
    home,
    "v01_functions/get_data.R",
    c("get_data <- function() return(1)", "# x")
  )
  f_known <- "v01_results/known/results.qs2"
  f_real <- "v01_results/real/results.qs2"
  differ <- paste0(
    ": these files differ from their md5 in the manifest: ",
    "v01_functions/double_it.R, v01_functions/get_data.R"
  )
  expect_identical(
    pbn_current(home),
    handover_expect(
      "results_current",
      c("FAIL", "FAIL"),
      c(f_known, f_real),
      paste0(c(f_known, f_real), differ)
    )
  )
})

test_that("pbn 2026-11-28: results_current gives a SKIP for a file only in the manifest, and compares no file only on the disk", {
  home <- local_pbn_project()
  md5 <- md5_at(home, pbn_source(home))
  pbn_manifest_results(
    home,
    "v01",
    "real",
    c(md5, "v01_functions/aaa_gone.R" = strrep("a", 32))
  )
  f <- "v01_results/real/results.qs2"
  expect_identical(
    pbn_current(home),
    handover_expect(
      "results_current",
      "SKIP",
      f,
      paste0(
        f,
        ": these files are not in home: v01_functions/aaa_gone.R, so not ",
        "every md5 was compared"
      )
    )
  )
  pbn_manifest_results(home, "v01", "real")
  lines_at(home, "v01_functions/aab_new.R", "f <- function() return(1)")
  expect_identical(pbn_current(home), handover_none("results_current"))
})

test_that("pbn 2026-11-28: results_current ignores the stale results of an older version", {
  home <- local_pbn_project()
  pbn_manifest_results(home, "v01", "real", c(v01_run.R = strrep("0", 32)))
  lines_at(home, "v02_run.R", readLines(file.path(home, "v01_run.R")))
  dir.create(file.path(home, "v02_functions"))
  file.copy(
    list.files(file.path(home, "v01_functions"), full.names = TRUE),
    file.path(home, "v02_functions")
  )
  pbn_manifest_results(home, "v02", "real")
  expect_identical(pbn_current(home), handover_none("results_current"))
  pbn_manifest_results(home, "v02", "real", c(v02_run.R = strrep("0", 32)))
  expect_identical(
    pbn_current(home),
    handover_expect(
      "results_current",
      "FAIL",
      "v02_results/real/results.qs2",
      paste0(
        "v02_results/real/results.qs2: these files differ from their md5 ",
        "in the manifest: v02_run.R"
      )
    )
  )
})

test_that("pbn 2026-11-28: results_current reads the results of the disk, also when git ignores them", {
  skip_if_not(nzchar(Sys.which("git")), "git is not installed")
  home <- local_pbn_project()
  lines_at(home, ".gitignore", "v01_results/")
  withr::local_envvar(GIT_CEILING_DIRECTORIES = dirname(home))
  system2("git", c("-C", shQuote(home), "init", "-q"))
  pbn_manifest_results(home, "v01", "real", c(v01_run.R = strrep("0", 32)))
  expect_identical(
    pbn_current(home)$detail,
    paste0(
      "v01_results/real/results.qs2: these files differ from their md5 in ",
      "the manifest: v01_run.R"
    )
  )
})

test_that("pbn 2026-11-28: results_current fails a manifest that names a file twice, also when its first md5 is current", {
  home <- local_pbn_project()
  md5 <- md5_at(home, pbn_source(home))
  twice <- c(md5, md5["v01_functions/double_it.R"])
  twice[length(twice)] <- strrep("b", 32)
  pbn_manifest_results(home, "v01", "real", twice)
  expect_identical(
    pbn_current(home)$detail,
    paste0(
      "v01_results/real/results.qs2: these files differ from their md5 in ",
      "the manifest: v01_functions/double_it.R"
    )
  )
  # The inert names of pbn leave the files out of the comparison.
  expect_identical(
    pbn_current(home, inert = "v01_functions/double_it.R"),
    handover_none("results_current")
  )
})

# An absent results file --------------------------------------------------------

# The two rules on the results file, named by rule.
results_rules <- list(
  results_contract = rule_results_contract,
  results_current = rule_results_current_files
)

test_that("results_contract and results_current fail an absent results file when the values file is there", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results", "v001"), recursive = TRUE)
  write_blocks(
    list(effect = data.frame(est = 1)),
    file.path(home, "results/v001/blocks.qs2"),
    fake_stamp()
  )
  for (rule in names(results_rules)) {
    expect_identical(
      results_rules[[rule]](home, list()),
      handover_expect(
        rule,
        "FAIL",
        "results/v001/results.qs2",
        paste(
          "results/v001/results.qs2 is absent, and it is needed by",
          "results/v001/blocks.qs2"
        )
      )
    )
  }
})

test_that("results_contract and results_current fail an absent results file when a draft of its version is there, also without a results folder", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "manuscript/built/v012_m09"), recursive = TRUE)
  dir.create(file.path(home, "manuscript/built/v013_m01"))
  # A file is no draft folder.
  lines_at(home, "manuscript/built/v099_m01", "x")
  want <- function(rule, by) {
    return(handover_expect(
      rule,
      "FAIL",
      "results/v013/results.qs2",
      paste(
        "results/v013/results.qs2 is absent, and it is needed by",
        by
      )
    ))
  }
  for (rule in names(results_rules)) {
    expect_identical(
      results_rules[[rule]](home, list()),
      want(rule, "manuscript/built/v013_m01")
    )
  }
  # The results of a newer label do not replace those of the draft.
  save_at(home, "results/v014/results.qs2", valid_results())
  expect_identical(
    rule_results_contract(home, list()),
    want("results_contract", "manuscript/built/v013_m01")
  )
  # A values file and a draft of one label give one row.
  unlink(file.path(home, "results"), recursive = TRUE)
  dir.create(file.path(home, "results/v013"), recursive = TRUE)
  write_blocks(
    list(effect = data.frame(est = 1)),
    file.path(home, "results/v013/blocks.qs2"),
    fake_stamp()
  )
  expect_identical(
    rule_results_contract(home, list()),
    want(
      "results_contract",
      "results/v013/blocks.qs2 and manuscript/built/v013_m01"
    )
  )
  save_at(home, "results/v013/results.qs2", valid_results())
  expect_identical(
    rule_results_contract(home, list()),
    handover_none("results_contract")
  )
})

test_that("blocks_only: true gives a SKIP for an absent results file, also through writeit_rules() and a rule set", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results", "v001"), recursive = TRUE)
  dir.create(file.path(home, "manuscript/built/v001_m01"), recursive = TRUE)
  write_blocks(
    list(effect = data.frame(est = 1)),
    file.path(home, "results/v001/blocks.qs2"),
    fake_stamp(source_md5 = {
      lines_at(home, "run.R", "run_all()")
      md5_at(home, "run.R")
    })
  )
  sets <- withr::local_tempdir()
  writeLines("extends: checkit_2026_01_01", file.path(home, "checkit.yml"))
  run <- function(rule, value) {
    writeLines(
      c(
        "packages: {stats: 0.0.1}",
        paste0(rule, ":"),
        "  level: fail",
        paste0("  blocks_only: ", value)
      ),
      file.path(sets, "checkit_2026_01_01.yml")
    )
    return(checkit::folder_findings(
      home,
      rules = writeit_rules("H")[rule],
      sets = sets
    ))
  }
  for (rule in names(results_rules)) {
    skip <- handover_expect(
      rule,
      "SKIP",
      "results/v001/results.qs2",
      paste(
        "results/v001/results.qs2 is on another computer.",
        "What was checked is the stamp of results/v001/blocks.qs2"
      )
    )
    expect_identical(
      results_rules[[rule]](home, list(), blocks_only = TRUE),
      skip
    )
    expect_identical(run(rule, "true"), skip)
    expect_identical(run(rule, "false")$status, "FAIL")
  }
  # blocks_only does not exempt a results file that is there.
  save_at(home, "results/v001/results.qs2", results_without_manifest())
  expect_identical(
    rule_results_contract(home, list(), blocks_only = TRUE)$status,
    "FAIL"
  )
})

# Two analysis versions ------------------------------------------------------------

test_that("results_contract and results_current check the results of the newest label and those of the draft, each file once", {
  home <- withr::local_tempdir()
  lines_at(home, "run.R", "x <- 1")
  good <- valid_results()
  good$manifest$source_md5 <- md5_at(home, "run.R")
  good$manifest$data_files <- NULL
  bad <- results_without_manifest()
  dir.create(file.path(home, "manuscript/built/v013_m01"), recursive = TRUE)
  save_at(home, "results/v013/results.qs2", bad)
  save_at(home, "results/v014/results.qs2", good)
  for (rule in names(results_rules)) {
    found <- results_rules[[rule]](home, list())
    expect_identical(found$status, "FAIL", info = rule)
    expect_identical(found$path, "results/v013/results.qs2", info = rule)
  }
  # Both files fail, in the order newest label, draft.
  save_at(home, "results/v014/results.qs2", bad)
  for (rule in names(results_rules)) {
    expect_identical(
      results_rules[[rule]](home, list())$path,
      c("results/v014/results.qs2", "results/v013/results.qs2"),
      info = rule
    )
  }
  # The draft and the newest label of one version give one row.
  unlink(file.path(home, "results/v014"), recursive = TRUE)
  for (rule in names(results_rules)) {
    expect_identical(
      results_rules[[rule]](home, list())$path,
      "results/v013/results.qs2",
      info = rule
    )
  }
  # A newer label without results gives a SKIP, and no PASS.
  save_at(home, "results/v013/results.qs2", good)
  dir.create(file.path(home, "results/v014"))
  for (rule in names(results_rules)) {
    expect_identical(
      results_rules[[rule]](home, list()),
      handover_expect(rule, "SKIP", "", "no results file for v014"),
      info = rule
    )
  }
})

test_that("the newest version with a values file needs its results file, also when a newer results folder is empty", {
  home <- withr::local_tempdir()
  for (v in c("v012", "v013", "v014")) {
    dir.create(file.path(home, "results", v), recursive = TRUE)
  }
  values <- list(effect = data.frame(est = 1))
  for (v in c("v012", "v013")) {
    write_blocks(values, file.path(home, "results", v, "blocks.qs2"), fake_stamp())
  }
  for (rule in names(results_rules)) {
    expect_identical(
      results_rules[[rule]](home, list()),
      handover_expect(
        rule,
        "FAIL",
        "results/v013/results.qs2",
        paste(
          "results/v013/results.qs2 is absent, and it is needed by",
          "results/v013/blocks.qs2"
        )
      ),
      info = rule
    )
  }
  # The file is there, and has no manifest.
  save_at(home, "results/v013/results.qs2", results_without_manifest())
  save_at(home, "results/v014/results.qs2", valid_results())
  found <- rule_results_contract(home, list())
  expect_identical(found$status, "FAIL")
  expect_identical(found$path, "results/v013/results.qs2")
})

test_that("check_blocks reads the values file of the newest version that has one, also when a newer results folder is empty", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results/v013"), recursive = TRUE)
  dir.create(file.path(home, "results/v014"))
  write_blocks_file(home, "effect")
  write_stamped(
    list(effect = data.frame(est = 1)),
    file.path(home, "results/v013/blocks.qs2"),
    file.path(home, "manuscript/blocks.R")
  )
  write_blocks_file(home, "counts")
  found <- rule_check_blocks(home, list())
  expect_identical(found$status, "FAIL")
  expect_identical(found$path, "results/v013/blocks.qs2")
  write_blocks_file(home, "effect")
  expect_identical(
    rule_check_blocks(home, list()),
    handover_none("check_blocks")
  )
})

test_that("with blocks_only, an absent results file of the draft gives a SKIP that names it, also when the newest version has a valid one", {
  home <- withr::local_tempdir()
  lines_at(home, "run.R", "x <- 1")
  good <- valid_results()
  good$manifest$source_md5 <- md5_at(home, "run.R")
  good$manifest$data_files <- NULL
  save_at(home, "results/v014/results.qs2", good)
  dir.create(file.path(home, "manuscript/built/v013_m01"), recursive = TRUE)
  for (rule in names(results_rules)) {
    expect_identical(
      results_rules[[rule]](home, list(), blocks_only = TRUE),
      handover_expect(
        rule,
        "SKIP",
        "results/v013/results.qs2",
        paste(
          "results/v013/results.qs2 is absent, and it is needed by",
          "manuscript/built/v013_m01"
        )
      ),
      info = rule
    )
  }
})

test_that("with blocks_only, the SKIP names a stamp only for a version that has its values file", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results/v014"), recursive = TRUE)
  dir.create(file.path(home, "manuscript/built/v013_m01"), recursive = TRUE)
  lines_at(home, "run.R", "x <- 1")
  write_blocks(
    list(effect = data.frame(est = 1)),
    file.path(home, "results/v014/blocks.qs2"),
    fake_stamp(source_md5 = md5_at(home, "run.R"))
  )
  for (rule in names(results_rules)) {
    expect_identical(
      results_rules[[rule]](home, list(), blocks_only = TRUE),
      handover_expect(
        rule,
        "SKIP",
        c("results/v014/results.qs2", "results/v013/results.qs2"),
        c(
          paste(
            "results/v014/results.qs2 is on another computer.",
            "What was checked is the stamp of results/v014/blocks.qs2"
          ),
          paste(
            "results/v013/results.qs2 is absent, and it is needed by",
            "manuscript/built/v013_m01"
          )
        )
      ),
      info = rule
    )
  }
})

# Each combination of files --------------------------------------------------------

# The status of the rows `found` as the runner prints the rule: FAIL before
# SKIP, and PASS for no row.
status_of_rows <- function(found) {
  for (s in c("FAIL", "SKIP")) {
    if (s %in% found$status) {
      return(s)
    }
  }
  return("PASS")
}

# The states of the folder results/<version>/: no folder, an empty folder,
# and the files in it. `valid` and `bare` are a results file with and without
# a manifest.
version_states <- list(
  none = NULL,
  empty = character(0),
  values = "values",
  valid = "valid",
  bare = "bare",
  values_valid = c("values", "valid"),
  values_bare = c("values", "bare")
)

# The status that each handover rule MUST give for one row `x` of the table,
# from the contract and not from the code: `old` and `new` are the states of
# v013 and v014, `draft` is the draft manuscript/built/v013_m01.
wanted_statuses <- function(x) {
  states <- list(v013 = version_states[[x$old]], v014 = version_states[[x$new]])
  labels <- names(states)[c(x$old, x$new) != "none"]
  has <- function(file) {
    return(names(states)[vapply(
      states,
      function(s) return(any(file %in% s)),
      logical(1)
    )])
  }
  newest <- utils::tail(labels, 1)
  values <- utils::tail(has("values"), 1)
  needed <- unique(c(values, if (x$draft) "v013"))
  results <- if (length(setdiff(needed, has(c("valid", "bare")))) > 0) {
    if (x$blocks_only) "SKIP" else "FAIL"
  } else if (length(intersect(newest, has(c("valid", "bare")))) == 0) {
    "SKIP"
  } else {
    "PASS"
  }
  # A results file without a manifest fails, whatever else is absent.
  if (any(c(needed, newest) %in% has("bare"))) {
    results <- "FAIL"
  }
  blocks_list <- if (!x$blocks_r) {
    if (length(needed) > 0) "FAIL" else "SKIP"
  } else {
    if (length(labels) > 0) "PASS" else "SKIP"
  }
  # The values files that check_blocks reads: the newest, and that of the
  # draft. Each needs its own results file, and blocks_only exempts an absent
  # one.
  read <- unique(c(values, if (x$draft) intersect("v013", has("values"))))
  unbound <- setdiff(read, has("valid"))
  if (x$blocks_only) {
    unbound <- intersect(unbound, has("bare"))
  }
  check_blocks <- if (length(values) == 0) {
    "SKIP"
  } else if (!x$blocks_r || length(unbound) > 0) {
    "FAIL"
  } else if (x$draft && !"v013" %in% has("values")) {
    "SKIP"
  } else {
    "PASS"
  }
  return(c(
    results_contract = results,
    results_current = results,
    blocks_list = blocks_list,
    check_blocks = check_blocks
  ))
}

test_that("check_blocks fails the older values file of the newest draft when blocks.R changed after it, and reads results_file", {
  home <- withr::local_tempdir()
  write_blocks_file(home, "effect")
  blocks_file <- file.path(home, "manuscript/blocks.R")
  values <- list(effect = data.frame(est = 1))
  dir.create(file.path(home, "manuscript/built/v013_m01"), recursive = TRUE)
  old <- file.path(home, "results/v013/blocks.qs2")
  dir.create(dirname(old), recursive = TRUE)
  write_stamped(values, old, blocks_file)
  lines <- readLines(blocks_file)
  writeLines(sub("results$estimates", "results$new", lines, fixed = TRUE), blocks_file)
  new <- file.path(home, "results/v014/blocks.qs2")
  dir.create(dirname(new))
  write_stamped(values, new, blocks_file)
  found <- rule_check_blocks(home, list())
  expect_identical(found$status, "FAIL")
  expect_identical(found$path, "results/v013/blocks.qs2")
  # The results file of the parameter results_file.
  unlink(file.path(home, "manuscript/built"), recursive = TRUE)
  expect_identical(rule_check_blocks(home, list()), handover_none("check_blocks"))
  file.rename(
    file.path(home, "results/v014/results.qs2"),
    file.path(home, "results/v014/other.qs2")
  )
  expect_identical(rule_check_blocks(home, list())$status, "FAIL")
  expect_identical(
    rule_check_blocks(home, list(), results_file = "results/{version}/other.qs2"),
    handover_none("check_blocks")
  )
})

test_that("check_blocks fails a values file without the attribute writeit_blocks", {
  home <- withr::local_tempdir()
  write_blocks_file(home, "effect")
  save_at(home, "results/v001/blocks.qs2", list(effect = data.frame(est = 1)))
  expect_identical(
    rule_check_blocks(home, list()),
    handover_expect(
      "check_blocks",
      "FAIL",
      "results/v001/blocks.qs2",
      paste0(
        "results/v001/blocks.qs2: the values have no attribute ",
        "writeit_blocks, so nothing tells which results and which code they ",
        "come from. Make the values again with writeit::make_blocks()"
      )
    )
  )
})

test_that("for each combination of draft, blocks file, results file, blocks.R and blocks_only, no handover rule gives a PASS on a missing file", {
  home <- withr::local_tempdir()
  lines_at(home, "run.R", "x <- 1")
  good <- valid_results()
  good$manifest$source_md5 <- md5_at(home, "run.R")
  good$manifest$data_files <- NULL
  # The values come from the file `valid`, and not from the file `bare`.
  write_blocks_file(home, "effect")
  for (v in c("v013", "v014")) {
    good$manifest$version <- v
    save_at(home, file.path("store", v, "valid"), good)
    save_at(home, file.path("store", v, "bare"), results_without_manifest())
    stamp <- blocks_stamp(
      file.path(home, "store", v, "valid"),
      file.path(home, "manuscript/blocks.R")
    )
    # The name of `valid` in the folder of the version.
    stamp$results_file <- "results.qs2"
    write_blocks(
      list(effect = data.frame(est = 1)),
      file.path(home, "store", v, "values"),
      stamp
    )
  }
  target <- c(
    values = "blocks.qs2",
    valid = "results.qs2",
    bare = "results.qs2"
  )
  fill <- function(version, state) {
    if (state == "none") {
      return(invisible(NULL))
    }
    folder <- file.path(home, "results", version)
    dir.create(folder, recursive = TRUE)
    for (f in version_states[[state]]) {
      file.copy(file.path(home, "store", version, f), file.path(folder, target[[f]]))
    }
    return(invisible(NULL))
  }
  table <- expand.grid(
    old = names(version_states),
    new = names(version_states),
    draft = c(FALSE, TRUE),
    blocks_r = c(FALSE, TRUE),
    blocks_only = c(FALSE, TRUE),
    stringsAsFactors = FALSE
  )
  expect_identical(nrow(table), 392L)
  got <- vector("list", nrow(table))
  want <- got
  for (i in seq_len(nrow(table))) {
    x <- table[i, ]
    unlink(file.path(home, c("results", "manuscript")), recursive = TRUE)
    fill("v013", x$old)
    fill("v014", x$new)
    if (x$draft) {
      dir.create(file.path(home, "manuscript/built/v013_m01"), recursive = TRUE)
    }
    if (x$blocks_r) {
      write_blocks_file(home, "effect")
    }
    only <- x$blocks_only
    got[[i]] <- c(
      results_contract = status_of_rows(
        rule_results_contract(home, list(), blocks_only = only)
      ),
      results_current = status_of_rows(
        rule_results_current_files(home, list(), blocks_only = only)
      ),
      blocks_list = status_of_rows(
        rule_blocks_list_static(home, list(code = character(0)))
      ),
      check_blocks = status_of_rows(rule_check_blocks(home, list(), blocks_only = only)
      )
    )
    want[[i]] <- wanted_statuses(x)
  }
  got <- cbind(table, do.call(rbind, got))
  want <- cbind(table, do.call(rbind, want))
  differs <- rowSums(got != want) > 0
  expect_identical(got[differs, ], want[differs, ])
  # The table holds each status of each rule.
  for (rule in names(want)[-(1:5)]) {
    expect_setequal(want[[rule]], c("PASS", "SKIP", "FAIL"))
  }
})
