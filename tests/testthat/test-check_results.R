rules <- c(
  "element_names",
  "allowed_objects",
  "no_row_per_person",
  "manifest_data",
  "manifest_source",
  "results_current"
)

test_that("check_results gives the 6 rules in order, and passes a valid object", {
  found <- check_results(valid_results())
  expect_identical(names(found), c("rule", "status", "detail"))
  expect_identical(found$rule, rules)
  expect_identical(found$status, c(rep("PASS", 5), "SKIP"))
  for (r in rules[1:5]) {
    checkit::expect_rule_green(r, found)
  }
  expect_identical(
    detail_of(found, "results_current"),
    "home is NULL, so no file to compare"
  )
})

test_that("check_results neither prints nor stops on odd input", {
  for (x in list(NULL, 1, "a", data.frame(a = 1), list(), list(1, 2))) {
    expect_silent(found <- check_results(x, messages = "not a list"))
    expect_identical(found$rule, rules)
    expect_true(all(found$status %in% c("PASS", "FAIL", "SKIP")))
  }
})

test_that("a legacy result gives SKIP on the manifest rules, and allowed_objects and no_row_per_person run", {
  found <- check_results(legacy_results())
  expect_identical(
    found$status,
    c("SKIP", "PASS", "PASS", "SKIP", "SKIP", "SKIP")
  )
  for (r in c("element_names", "manifest_data", "manifest_source")) {
    expect_identical(detail_of(found, r), legacy_detail_text, info = r)
  }
  expect_identical(detail_of(found, "results_current"), legacy_detail_text)
  # results_current gives SKIP on a legacy result with a home too.
  expect_identical(
    status_of(
      check_results(legacy_results(), home = tempdir()),
      "results_current"
    ),
    "SKIP"
  )
  expect_identical(
    detail_of(found, "no_row_per_person"),
    "n_rows_data is NA, so nothing to check"
  )
  # allowed_objects runs on a legacy result.
  x <- legacy_results()
  x$fn <- function() return(1)
  found <- check_results(x)
  checkit::expect_rule_red("allowed_objects", found)
  expect_identical(
    detail_of(found, "allowed_objects"),
    "not allowed: x$fn (class function): convert it to a data.frame or a plain list"
  )
})

test_that("the details of a legacy result name the writer of messages", {
  messages <- writeit_messages()
  messages$writer <- "other::save()"
  found <- check_results(legacy_results(), messages = messages)
  expect_identical(
    detail_of(found, "manifest_source"),
    paste(
      "x has no manifest, so it was written before the manifest. Write it",
      "again with other::save() to check this rule"
    )
  )
})

test_that("writeit_messages gives the 15 texts", {
  m <- writeit_messages()
  expect_identical(
    names(m),
    c(
      "program",
      "writer",
      "block",
      "make_blocks",
      "read_blocks",
      "formatters_file",
      "make_checklists",
      "render_built",
      "copy_outputs",
      "source_md5_out",
      "block_needed",
      "check_all",
      "check_help",
      "guidelines_help",
      "rules_help"
    )
  )
  expect_true(all(vapply(m, is.character, logical(1))))
  expect_identical(m$writer, "writeit::write_results()")
})

test_that("element_names fails a name fault, also on a legacy result", {
  m <- valid_results()["manifest"]
  cases <- list(
    two_manifests = list(
      x = c(m, m, list(a = 1)),
      detail = "manifest MUST NOT be there more than once; more than once: manifest"
    ),
    unnamed = list(
      x = c(m, list(a = 1, 2)),
      detail = "these elements have no name: 3"
    ),
    not_syntactic = list(
      x = c(m, list(`my table` = data.frame(a = 1), `if` = 1)),
      detail = "these names are not syntactic: \"my table\", \"if\""
    ),
    twice = list(
      x = c(m, list(a = 1, a = 2)),
      detail = "more than once: a"
    ),
    not_a_list = list(
      x = data.frame(a = 1),
      detail = "the object is not a list"
    ),
    legacy_twice = list(
      x = list(a = 1, a = 2),
      detail = "more than once: a"
    ),
    legacy_unnamed = list(
      x = list(1),
      detail = "these elements have no name: 1"
    )
  )
  for (nm in names(cases)) {
    found <- check_results(cases[[nm]]$x)
    checkit::expect_rule_red("element_names", found)
    expect_identical(
      detail_of(found, "element_names"),
      cases[[nm]]$detail,
      info = nm
    )
  }
})

test_that("element_names passes a manifest and nothing else", {
  found <- check_results(valid_results()["manifest"])
  checkit::expect_rule_green("element_names", found)
  expect_identical(
    detail_of(found, "element_names"),
    "manifest, and each other element with a unique syntactic name"
  )
})

test_that("allowed_objects passes a tte_observed_var list and fails the same list holding a function", {
  x <- valid_results()
  x$observed <- structure(list(a = 1), class = "tte_observed_var")
  found <- check_results(x)
  checkit::expect_rule_green("allowed_objects", found)
  expect_identical(
    detail_of(found, "allowed_objects"),
    "each element is a data.frame, an atomic vector, NULL or a list of these"
  )
  x$observed <- structure(
    list(a = 1, f = function() return(1)),
    class = "tte_observed_var"
  )
  found <- check_results(x)
  checkit::expect_rule_red("allowed_objects", found)
  expect_identical(
    detail_of(found, "allowed_objects"),
    "not allowed: x$observed$f (class function): convert it to a data.frame or a plain list"
  )
})

test_that("allowed_objects passes a POSIXlt and a package_version, and check_results does not stop on them", {
  # Each class is a list whose `[[` method gives the same class again. The
  # walk MUST take the elements without that method, or it never ends.
  values <- list(
    posixlt = as.POSIXlt("2026-01-01", tz = "UTC"),
    package_version = package_version("1.2.3")
  )
  for (nm in names(values)) {
    x <- valid_results()
    x$extra$item <- values[[nm]]
    status <- tryCatch(
      status_of(check_results(x), "allowed_objects"),
      error = function(e) return(paste("ERROR:", conditionMessage(e)))
    )
    expect_identical(status, "PASS", info = nm)
  }
})

test_that("allowed_objects fails a call, a formula, an environment, an S4 object, an R6 object and an lm", {
  fit_data <- data.frame(u = 1:5, w = c(2, 4, 5, 4, 5))
  bad <- list(
    call = list(value = quote(f(a)), class = "call"),
    formula = list(value = w ~ u, class = "formula"),
    env = list(value = new.env(), class = "environment"),
    s4 = list(
      value = asS4(structure(c(1, 2), class = "fake_s4")),
      class = "fake_s4"
    ),
    # An R6 object is an environment of the class R6.
    r6 = list(
      value = structure(new.env(), class = c("counter", "R6")),
      class = "counter/R6"
    ),
    lm = list(value = lm(w ~ u, data = fit_data), class = "lm"),
    glm = list(value = glm(w ~ u, data = fit_data), class = "glm/lm")
  )
  for (nm in names(bad)) {
    x <- valid_results()
    x$extra$item <- bad[[nm]]$value
    found <- check_results(x)
    checkit::expect_rule_red("allowed_objects", found)
    advice <- if (nm %in% c("lm", "glm")) {
      "save its table of coefficients as a data.frame"
    } else if (nm == "formula") {
      "save it as text with deparse()"
    } else {
      "convert it to a data.frame or a plain list"
    }
    expect_identical(
      detail_of(found, "allowed_objects"),
      paste0(
        "not allowed: x$extra$item (class ",
        bad[[nm]]$class,
        "): ",
        advice
      ),
      info = nm
    )
  }
})

test_that("allowed_objects walks attributes and list columns", {
  fit_data <- data.frame(u = 1:5, w = c(2, 4, 5, 4, 5))
  x <- valid_results()
  x$extra$frame <- model.frame(w ~ u, data = fit_data)
  x$extra$v <- structure(1, f = function() return(1))
  x$tables$fits <- data.frame(outcome = "b")
  x$tables$fits$fit <- list(lm(w ~ u, data = fit_data))
  found <- check_results(x)
  checkit::expect_rule_red("allowed_objects", found)
  expect_identical(
    detail_of(found, "allowed_objects"),
    paste0(
      "not allowed: x$tables$fits$fit[[1]] (class lm): save its table of ",
      "coefficients as a data.frame; attr(x$extra$frame, \"terms\") (class ",
      "terms/formula): save it as text with deparse(); attr(x$extra$v, ",
      "\"f\") (class function): convert it to a data.frame or a plain list"
    )
  )
})

test_that("no_row_per_person fails a data.frame and a vector with n_rows_data values, and names the path", {
  x <- valid_results()
  x$by_outcome <- list(a = list(raw = list(people = data.frame(id = 1:40))))
  x$fitted <- seq(0.1, 4, by = 0.1)
  found <- check_results(x)
  checkit::expect_rule_red("no_row_per_person", found)
  expect_identical(
    detail_of(found, "no_row_per_person"),
    paste(
      "x$by_outcome$a$raw$people (a data.frame with 40 rows), x$fitted",
      "(length 40) has one value for each row of the data. Save a summary of",
      "it instead. If it is an aggregate that has this size by chance,",
      "change its shape so that the size differs, for example to a long",
      "data.frame with an explicit grouping column, and say so in a comment"
    )
  )
})

test_that("no_row_per_person does not walk exclusions, a table with one row for each step", {
  x <- valid_results()
  x$manifest$n_rows_data <- 2L
  x$estimates <- NULL
  x$tables <- NULL
  x$exclusions <- data.frame(
    step = c("age 18 or more", "no missing outcome"),
    n_before = c(4, 3),
    n_excluded = c(1, 1),
    n_after = c(3, 2)
  )
  found <- check_results(x)
  checkit::expect_rule_green("no_row_per_person", found)
  expect_identical(
    detail_of(found, "no_row_per_person"),
    paste(
      "no data.frame has 2 rows, and no vector or matrix has 2 values in",
      "one dimension"
    )
  )
})

test_that("no_row_per_person reads n_rows_before_exclusions, n_rows_after_exclusions and n_rows_lists", {
  for (field in c("n_rows_before_exclusions", "n_rows_after_exclusions")) {
    x <- valid_results()
    x$manifest[[field]] <- 12L
    x$pop <- data.frame(id = 1:12)
    found <- check_results(x)
    checkit::expect_rule_red("no_row_per_person", found)
    expect_identical(
      detail_of(found, "no_row_per_person"),
      paste(
        "x$pop (a data.frame with 12 rows) has one value for each row of the",
        "data. Save a summary of it instead. If it is an aggregate that has",
        "this size by chance, change its shape so that the size differs, for",
        "example to a long data.frame with an explicit grouping column, and",
        "say so in a comment"
      ),
      info = field
    )
  }
  x <- valid_results()
  x$manifest$n_rows_lists <- list(d = c(7L, 9L))
  x$pop <- matrix(0, 9, 2)
  found <- check_results(x)
  checkit::expect_rule_red("no_row_per_person", found)
  expect_identical(
    detail_of(found, "no_row_per_person"),
    paste(
      "x$pop (dimensions 9x2) has one value for each row of the data. Save a",
      "summary of it instead. If it is an aggregate that has this size by",
      "chance, change its shape so that the size differs, for example to a",
      "long data.frame with an explicit grouping column, and say so in a",
      "comment"
    )
  )
})

test_that("no_row_per_person passes with its detail, and checks nothing without a count of 2 or more", {
  found <- check_results(valid_results())
  checkit::expect_rule_green("no_row_per_person", found)
  expect_identical(
    detail_of(found, "no_row_per_person"),
    paste(
      "no data.frame has 40 rows, and no vector or matrix has 40 values in",
      "one dimension"
    )
  )
  # The vectors of the manifest are not walked.
  x <- valid_results()
  x$manifest$packages <- setNames(rep("1.0", 40), paste0("p", 1:40))
  expect_identical(status_of(check_results(x), "no_row_per_person"), "PASS")
  for (n in 0:1) {
    x <- valid_results()
    x$manifest$n_rows_data <- n
    x$one <- 0.5
    found <- check_results(x)
    checkit::expect_rule_green("no_row_per_person", found)
    expect_identical(
      detail_of(found, "no_row_per_person"),
      paste0("n_rows_data is ", n, ", less than 2, so nothing to check"),
      info = n
    )
  }
  x <- valid_results()
  x$manifest$n_rows_data <- NULL
  x$people <- data.frame(id = 1:40)
  found <- check_results(x)
  checkit::expect_rule_green("no_row_per_person", found)
  expect_identical(
    detail_of(found, "no_row_per_person"),
    "n_rows_data is NA, so nothing to check"
  )
})

test_that("manifest_data passes data_files with and without md5, and without data_files", {
  x <- valid_results()
  found <- check_results(x)
  checkit::expect_rule_green("manifest_data", found)
  expect_identical(
    detail_of(found, "manifest_data"),
    "manifest$data_files names each data file once, with its size and mtime"
  )
  x$manifest$data_files$md5 <- "00112233445566778899aabbccddeeff"
  expect_identical(status_of(check_results(x), "manifest_data"), "PASS")
  x$manifest$data_files$md5 <- NA_character_
  expect_identical(status_of(check_results(x), "manifest_data"), "PASS")
  x$manifest$data_files <- x$manifest$data_files[0, ]
  expect_identical(status_of(check_results(x), "manifest_data"), "PASS")
  x$manifest$data_files <- NULL
  found <- check_results(x)
  checkit::expect_rule_green("manifest_data", found)
  expect_identical(
    detail_of(found, "manifest_data"),
    "the manifest names no data files, so nothing to check"
  )
})

test_that("manifest_data fails a bad data_files and a manifest that is not a list", {
  fault <- paste(
    "manifest$data_files is not a data.frame with the columns file, size",
    "and mtime, or file, size, mtime and md5: each file once and named,",
    "each size a number of 0 or more, each mtime a number, and each md5",
    "32 lower-case hex digits or NA"
  )
  ok <- data.frame(file = "main/d.csv", size = 120, mtime = 1.8e9)
  cases <- list(
    not_a_frame = list(file = "a"),
    no_mtime = ok[c("file", "size")],
    extra_column = cbind(ok, other = 1),
    empty_file = transform(ok, file = ""),
    twice = rbind(ok, ok),
    negative_size = transform(ok, size = -1),
    text_mtime = transform(ok, mtime = "x"),
    bad_md5 = transform(ok, md5 = "ABC")
  )
  for (nm in names(cases)) {
    x <- valid_results()
    x$manifest$data_files <- cases[[nm]]
    found <- check_results(x)
    checkit::expect_rule_red("manifest_data", found)
    expect_identical(detail_of(found, "manifest_data"), fault, info = nm)
  }
  x <- valid_results()
  x$manifest <- "v01"
  found <- check_results(x)
  checkit::expect_rule_red("manifest_data", found)
  expect_identical(detail_of(found, "manifest_data"), "manifest is not a list")
})

test_that("manifest_source passes any named md5 values, with no run script", {
  x <- valid_results()
  x$manifest$source_md5 <- c(analysis.R = "00112233445566778899aabbccddeeff")
  found <- check_results(x)
  checkit::expect_rule_green("manifest_source", found)
  expect_identical(
    detail_of(found, "manifest_source"),
    "the manifest has source_md5, with the md5 of each source file"
  )
})

test_that("manifest_source fails a missing, bad or repeated source_md5", {
  bad_form <- paste(
    "manifest$source_md5 is not a named character vector of md5 values,",
    "each a string of 32 lower-case hex digits"
  )
  h <- "00112233445566778899aabbccddeeff"
  cases <- list(
    missing = list(
      value = NULL,
      detail = paste(
        "manifest has no source_md5. Write the results again with",
        "writeit::write_results()"
      )
    ),
    empty = list(
      value = setNames(character(0), character(0)),
      detail = bad_form
    ),
    unnamed = list(value = h, detail = bad_form),
    empty_name = list(value = setNames(h, ""), detail = bad_form),
    upper_case = list(value = c(run.R = toupper(h)), detail = bad_form),
    na = list(value = c(run.R = NA_character_), detail = bad_form),
    twice = list(
      value = c(run.R = h, run.R = h),
      detail = "manifest$source_md5 names a file more than once: run.R"
    )
  )
  for (nm in names(cases)) {
    x <- valid_results()
    x$manifest["source_md5"] <- list(cases[[nm]]$value)
    found <- check_results(x)
    checkit::expect_rule_red("manifest_source", found)
    expect_identical(
      detail_of(found, "manifest_source"),
      cases[[nm]]$detail,
      info = nm
    )
  }
})

test_that("results_current passes when each md5 matches its file in home", {
  h <- local_home()
  found <- check_results(h$x, home = h$home)
  checkit::expect_rule_green("results_current", found)
  expect_identical(
    detail_of(found, "results_current"),
    "each of the 3 md5 values in the manifest matches its file in home"
  )
})

test_that("results_current fails a changed file and names it", {
  h <- local_home()
  writeLines("x <- 2", file.path(h$home, "run.R"))
  writeLines("a,b\n1,3", file.path(h$home, "main", "d.csv"))
  found <- check_results(h$x, home = h$home)
  checkit::expect_rule_red("results_current", found)
  expect_identical(
    detail_of(found, "results_current"),
    "these files differ from their md5 in the manifest: run.R, main/d.csv"
  )
})

test_that("results_current gives SKIP and names an absent file", {
  h <- local_home()
  unlink(file.path(h$home, "functions", "cfg.R"))
  found <- check_results(h$x, home = h$home)
  expect_identical(status_of(found, "results_current"), "SKIP")
  expect_identical(
    detail_of(found, "results_current"),
    "these files are not in home: functions/cfg.R, so not every md5 was compared"
  )
})

test_that("results_current gives SKIP when home is NULL or no md5 was recorded", {
  h <- local_home()
  found <- check_results(h$x)
  expect_identical(status_of(found, "results_current"), "SKIP")
  expect_identical(
    detail_of(found, "results_current"),
    "home is NULL, so no file to compare"
  )
  x <- h$x
  x$manifest$source_md5 <- NULL
  x$manifest$data_files$md5 <- NA_character_
  found <- check_results(x, home = h$home)
  expect_identical(status_of(found, "results_current"), "SKIP")
  expect_identical(
    detail_of(found, "results_current"),
    "the manifest records no md5, so nothing to compare"
  )
  found <- check_results(h$x, home = c("a", "b"))
  expect_identical(
    detail_of(found, "results_current"),
    "home is not one folder, so no file to compare"
  )
})

test_that("results_current compares only the data files with an md5", {
  h <- local_home()
  x <- h$x
  x$manifest$data_files <- rbind(
    x$manifest$data_files,
    data.frame(file = "main/gone.csv", size = 1, mtime = 1, md5 = NA)
  )
  found <- check_results(x, home = h$home)
  expect_identical(status_of(found, "results_current"), "PASS")
})
