# The rule functions behind check_results(). Each rule returns one row: rule,
# status, detail.

result_row <- function(rule, failures, pass_detail) {
  if (length(failures) == 0) {
    return(data.frame(rule = rule, status = "PASS", detail = pass_detail))
  }
  return(data.frame(
    rule = rule,
    status = "FAIL",
    detail = paste(failures, collapse = "; ")
  ))
}

skip_row <- function(rule, detail) {
  return(data.frame(rule = rule, status = "SKIP", detail = detail))
}

# TRUE for a list with no element manifest: a result written before the
# manifest.
is_legacy <- function(x) {
  return(is.list(x) && !is.data.frame(x) && !"manifest" %in% names(x))
}

# The detail of a manifest rule on a result written before the manifest.
legacy_detail <- function(messages) {
  return(paste0(
    "x has no manifest, so it was written before the manifest. Write it ",
    "again with ",
    message_text(messages, "writer"),
    " to check this rule"
  ))
}

# The manifest of `x`, or NULL.
manifest_of <- function(x) {
  if (!is.list(x)) {
    return(NULL)
  }
  return(x[["manifest"]])
}

rule_element_names <- function(x, messages) {
  rule <- "element_names"
  if (!is.list(x) || is.data.frame(x)) {
    return(result_row(rule, "the object is not a list", ""))
  }
  nm <- names(x)
  if (is.null(nm)) {
    nm <- rep("", length(x))
  }
  nm[is.na(nm)] <- ""
  failures <- character(0)
  if (sum(nm == "manifest") > 1) {
    failures <- "manifest MUST NOT be there more than once"
  }
  failures <- c(failures, name_failures(nm))
  if (length(failures) == 0 && is_legacy(x)) {
    return(skip_row(rule, legacy_detail(messages)))
  }
  return(result_row(
    rule,
    failures,
    "manifest, and each other element with a unique syntactic name"
  ))
}

# The failures of the names `nm` of the results: an element without a name,
# a name that is not syntactic, and a name that is there more than once. A
# missing name is "".
name_failures <- function(nm) {
  failures <- character(0)
  unnamed <- which(!nzchar(nm))
  if (length(unnamed) > 0) {
    failures <- paste(
      "these elements have no name:",
      paste(unnamed, collapse = ", ")
    )
  }
  bad <- unique(nm[nzchar(nm) & make.names(nm) != nm])
  if (length(bad) > 0) {
    failures <- c(
      failures,
      paste(
        "these names are not syntactic:",
        paste(dQuote(bad, FALSE), collapse = ", ")
      )
    )
  }
  twice <- unique(nm[nzchar(nm) & duplicated(nm)])
  if (length(twice) > 0) {
    failures <- c(
      failures,
      paste("more than once:", paste(twice, collapse = ", "))
    )
  }
  return(failures)
}

rule_allowed_objects <- function(x) {
  found <- find_paths(x, "x", disallowed_class)
  failures <- if (length(found) > 0) {
    paste0(
      "not allowed: ",
      paste0(
        names(found),
        " (class ",
        found,
        "): ",
        vapply(found, advice_for, character(1)),
        collapse = "; "
      )
    )
  } else {
    character(0)
  }
  return(result_row(
    "allowed_objects",
    failures,
    paste(
      "each element is a data.frame, an atomic vector, NULL or a list",
      "of these"
    )
  ))
}

rule_no_row_per_person <- function(x) {
  rule <- "no_row_per_person"
  m <- manifest_of(x)
  # The manifest is the writer's. A vector in it, such as packages, can have
  # n values by chance. So is exclusions, with one row for each step: k
  # steps and k people would fail it.
  nm <- names(x)
  results <- if (!is.list(x)) {
    list()
  } else if (is.null(nm)) {
    x
  } else {
    x[is.na(nm) | !nm %in% c("manifest", "exclusions")]
  }
  # The rows of the data, and for a cohort also the rows given to the
  # pipeline before its exclusions and the rows after them.
  n <- if (is.list(m)) {
    c(
      m[["n_rows_data"]],
      m[["n_rows_before_exclusions"]],
      m[["n_rows_after_exclusions"]],
      list_rows(m[["n_rows_lists"]])
    )
  } else {
    NULL
  }
  # One number, or one for each data element. An element that is not a
  # data.frame has NA.
  n <- if (is.numeric(n)) unique(n[!is.na(n)]) else numeric(0)
  if (length(n) == 0) {
    return(result_row(
      rule,
      character(0),
      "n_rows_data is NA, so nothing to check"
    ))
  }
  # One value is not a value for each person, so 0 and 1 check nothing.
  small <- n[n < 2]
  n <- n[n >= 2]
  if (length(n) == 0) {
    return(result_row(
      rule,
      character(0),
      paste0(
        "n_rows_data is ",
        paste(small, collapse = ", "),
        ", less than 2, so nothing to check"
      )
    ))
  }
  where <- find_paths(results, "x", function(o) return(person_size(o, n)))
  sizes <- paste(n, collapse = " or ")
  return(result_row(
    rule,
    person_failures(where),
    paste0(
      "no data.frame has ",
      sizes,
      " rows, and no vector or matrix has ",
      sizes,
      " values in one dimension"
    )
  ))
}

# The rows of each data.frame of the lists of data.frames in
# manifest$n_rows_lists `x`, as one integer vector, or NULL.
list_rows <- function(x) {
  if (!is.list(x) || length(x) == 0) {
    return(NULL)
  }
  n <- unlist(x, use.names = FALSE)
  return(if (is.numeric(n)) n else NULL)
}

# The failure of no_row_per_person for the paths `where`, or character(0).
person_failures <- function(where) {
  if (length(where) == 0) {
    return(character(0))
  }
  return(paste0(
    paste0(names(where), " (", where, ")", collapse = ", "),
    " has one value for each row of the data. Save a summary of it ",
    "instead. If it is an aggregate that has this size by chance, change ",
    "its shape so that the size differs, for example to a long data.frame ",
    "with an explicit grouping column, and say so in a comment"
  ))
}

rule_manifest_data <- function(x, messages) {
  rule <- "manifest_data"
  if (is_legacy(x)) {
    return(skip_row(rule, legacy_detail(messages)))
  }
  m <- manifest_of(x)
  if (!is.list(m)) {
    return(result_row(rule, "manifest is not a list", ""))
  }
  d <- m[["data_files"]]
  if (is.null(d)) {
    return(result_row(
      rule,
      character(0),
      "the manifest names no data files, so nothing to check"
    ))
  }
  failures <- if (is_data_files(d)) {
    character(0)
  } else {
    paste(
      "manifest$data_files is not a data.frame with the columns file, size",
      "and mtime, or file, size, mtime and md5: each file once and named,",
      "each size a number of 0 or more, each mtime a number, and each md5",
      "32 lower-case hex digits or NA"
    )
  }
  return(result_row(
    rule,
    failures,
    "manifest$data_files names each data file once, with its size and mtime"
  ))
}

rule_manifest_source <- function(x, messages) {
  rule <- "manifest_source"
  if (is_legacy(x)) {
    return(skip_row(rule, legacy_detail(messages)))
  }
  m <- manifest_of(x)
  if (!is.list(m)) {
    return(result_row(rule, "manifest is not a list", ""))
  }
  return(result_row(
    rule,
    source_md5_failure(m, messages),
    "the manifest has source_md5, with the md5 of each source file"
  ))
}

# The failure of the rule manifest_source for the manifest `m`, or
# character(0).
source_md5_failure <- function(m, messages) {
  s <- m[["source_md5"]]
  if (is.null(s)) {
    return(paste0(
      "manifest has no source_md5. Write the results again with ",
      message_text(messages, "writer")
    ))
  }
  if (!is_data_md5(s) || length(s) == 0) {
    return(paste(
      "manifest$source_md5 is not a named character vector of md5 values,",
      "each a string of 32 lower-case hex digits"
    ))
  }
  twice <- unique(names(s)[duplicated(names(s))])
  if (length(twice) > 0) {
    return(paste(
      "manifest$source_md5 names a file more than once:",
      paste(twice, collapse = ", ")
    ))
  }
  return(character(0))
}

rule_results_current <- function(x, home, messages) {
  rule <- "results_current"
  if (is_legacy(x)) {
    return(skip_row(rule, legacy_detail(messages)))
  }
  m <- manifest_of(x)
  if (!is.list(m)) {
    return(skip_row(rule, "manifest is not a list, so nothing to compare"))
  }
  md5 <- recorded_md5(m)
  if (length(md5) == 0) {
    return(skip_row(
      rule,
      "the manifest records no md5, so nothing to compare"
    ))
  }
  if (is.null(home)) {
    return(skip_row(rule, "home is NULL, so no file to compare"))
  }
  if (!is_one_string(home)) {
    return(skip_row(rule, "home is not one folder, so no file to compare"))
  }
  paths <- file.path(home, names(md5))
  absent <- !utils::file_test("-f", paths)
  now <- rep(NA_character_, length(md5))
  now[!absent] <- unname(tools::md5sum(paths[!absent]))
  differ <- !absent & (is.na(now) | now != md5)
  if (any(differ)) {
    return(result_row(
      rule,
      paste(
        "these files differ from their md5 in the manifest:",
        paste(unique(names(md5)[differ]), collapse = ", ")
      ),
      ""
    ))
  }
  if (any(absent)) {
    return(skip_row(
      rule,
      paste0(
        "these files are not in home: ",
        paste(unique(names(md5)[absent]), collapse = ", "),
        ", so not every md5 was compared"
      )
    ))
  }
  return(result_row(
    rule,
    character(0),
    paste0(
      "each of the ",
      length(md5),
      " md5 values in the manifest matches its file in home"
    )
  ))
}

# The md5 values of the manifest `m`, named by file: each valid entry of
# source_md5, and each non-NA md5 of data_files.
recorded_md5 <- function(m) {
  s <- m[["source_md5"]]
  out <- if (is.character(s) && !is.null(names(s))) s else character(0)
  d <- m[["data_files"]]
  if (is.data.frame(d) && all(c("file", "md5") %in% names(d))) {
    out <- c(out, named_values(d$md5, d$file))
  }
  keep <- is_md5_each(out) &
    !is.na(names(out)) &
    nzchar(names(out))
  return(out[keep])
}

# `values` as a character vector named by `nms`, or character(0) when either
# is not character.
named_values <- function(values, nms) {
  if (!is.character(values) || !is.character(nms)) {
    return(character(0))
  }
  names(values) <- nms
  return(values)
}

# TRUE for a fingerprint of the data files: the columns file, size and
# mtime, and MAY have md5 after them.
is_data_files <- function(x) {
  if (!is.data.frame(x) || !is_data_files_cols(names(x))) {
    return(FALSE)
  }
  return(is_data_files_values(x))
}

# TRUE when `cols` is file, size and mtime, or those and md5, in that order.
is_data_files_cols <- function(cols) {
  return(
    identical(cols, c("file", "size", "mtime")) ||
      identical(cols, c("file", "size", "mtime", "md5"))
  )
}

# TRUE when the values of the data.frame `x`, with the columns of
# is_data_files_cols(), obey the rules of the rule manifest_data.
is_data_files_values <- function(x) {
  return(
    is_file_names(x$file) &&
      is_numbers(x$size) &&
      all(x$size >= 0) &&
      is_numbers(x$mtime) &&
      (is.null(x$md5) || is_md5_or_na(x$md5))
  )
}

# TRUE for a character vector of md5 values, each 32 lower-case hex digits or
# NA.
is_md5_or_na <- function(x) {
  if (!is.character(x)) {
    return(all(is.na(x)) && is.logical(x))
  }
  return(all(is.na(x) | grepl("^[0-9a-f]{32}$", x)))
}

# TRUE for each element of `x` that is one md5 as tools::md5sum() writes it.
is_md5_each <- function(x) {
  return(!is.na(x) & grepl("^[0-9a-f]{32}$", x))
}

# TRUE for a character vector of names that are not empty, each once.
is_file_names <- function(x) {
  return(
    is.character(x) && !anyNA(x) && all(nzchar(x)) && anyDuplicated(x) == 0
  )
}

# TRUE for a numeric vector of finite numbers.
is_numbers <- function(x) {
  return(is.numeric(x) && all(is.finite(x)))
}

# A named character vector of md5 values, as `source_md5`.
is_data_md5 <- function(x) {
  nm <- names(x)
  return(
    is.character(x) &&
      !is.null(nm) &&
      !anyNA(nm) &&
      all(nzchar(nm)) &&
      all(grepl("^[0-9a-f]{32}$", x))
  )
}

is_one_string <- function(x) {
  return(is.character(x) && length(x) == 1 && !is.na(x))
}
