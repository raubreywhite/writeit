# What a draft and its figures and tables show: the digests of drawn_items() in
# the record of draw_blocks(), the record of render_built(), and the rule
# draft_current, which compares the second with the files as they are now. The rule
# drawings_current compares the first.

# The digests of the figures and the tables of the blocks file `blocks_file`,
# for the values `values` with their stamp. A data.frame with one row for each
# figure file and for each sheet of a workbook, in radix order of the files and
# then in the order of the blocks: `name`, the file; `item`, the figure or the
# sheet; and `digest`. It parses `blocks_file` and `formatters_file` and runs no
# function of them.
#
# A digest covers the value, the declaration, the rule of the background or of the
# cells of a workbook (figure_background and book_cells), each function and constant of
# `blocks_file` and `formatters_file`, and source_md5, run_all and fake of the
# stamp. It covers the value code too, because a drawing function MAY call it. The
# digest of an external() is external_digest(), with the image in the project `home`.
# The name of a file of fake values has fake_prefix. The digest of a PDF covers
# pdf_device_name too, so a PDF of another device is old.
drawn_items <- function(values, blocks_file, formatters_file, home = ".") {
  shape <- checked_shape(blocks_file)
  stamp <- attr(values, stamp_attribute)
  shared <- c(
    paste("fake", stamp[["fake"]]),
    paste("run_all", stamp[["run_all"]]),
    source_tokens(stamp[["source_md5"]]),
    all_tokens(shape$tokens),
    "formatters",
    all_tokens(formatters_code(formatters_file)$tokens)
  )
  # is_declared() passed each call, so it runs only figure(), table_sheet() or
  # external().
  env <- list2env(lapply(shape$functions, eval, envir = baseenv()))
  file_of <- function(name) return(value_file(name, stamp[["fake"]]))
  rows <- list()
  for (k in names(shape$elements)) {
    e <- shape$elements[[k]]
    value <- value_tokens(values[[k]])
    for (what in c("figure", "table")) {
      code <- e$args[[what]]
      if (is.null(code)) {
        next
      }
      x <- check_shown(eval(code, env), what)
      rows[[length(rows) + 1]] <- if (is_external(x)) {
        data.frame(
          name = external_files(x),
          item = x$name,
          digest = external_digest(x, home)
        )
      } else if (what == "figure") {
        tokens <- c(shared, code_tokens(code), value)
        ground <- paste("background", figure_background)
        by_format <- c(
          pdf = tokens_md5(c(tokens, ground, pdf_device_name)),
          png = tokens_md5(c(tokens, ground))
        )
        digest <- c(by_format[x$formats], tokens_md5(c(tokens, book_cells)))
        data.frame(
          name = file_of(c(
            paste0(x$name, ".", x$formats),
            display_figure_data_file
          )),
          item = x$name,
          digest = unname(digest)
        )
      } else {
        data.frame(
          name = file_of(display_tables_file),
          item = x$name,
          digest = tokens_md5(c(
            shared,
            e$format,
            code_tokens(code),
            value,
            book_cells
          ))
        )
      }
    }
  }
  none <- data.frame(
    name = character(0),
    item = character(0),
    digest = character(0)
  )
  out <- do.call(rbind, c(list(none), rows))
  out <- out[order(out$name, method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  return(out)
}

# The tokens of the source_md5 `x` of a stamp. The order of the files counts: when
# two files assign one name, the last one wins.
source_tokens <- function(x) {
  return(c(
    "source_md5",
    vapply(
      names(x),
      byte_token,
      character(1),
      type = "name",
      USE.NAMES = FALSE
    ),
    unname(x)
  ))
}

# The value `x` of a block as a character vector of tokens, with its types and
# its attributes. It does not use serialize(), whose bytes hold the version of
# R. The address of a data.table is no part of the value.
value_tokens <- function(x) {
  attrs <- attributes(x)
  attrs <- attrs[setdiff(names(attrs), ".internal.selfref")]
  attributes(x) <- NULL
  tokens <- if (is.list(x)) {
    unlist(lapply(x, value_tokens))
  } else if (is.character(x)) {
    vapply(x, text_token, character(1), USE.NAMES = FALSE)
  } else if (is.numeric(x) || is.complex(x)) {
    number_text(x)
  } else if (is.atomic(x)) {
    as.character(x)
  } else {
    code_tokens(x)
  }
  labels <- lapply(names(attrs), function(n) {
    return(c(byte_token("attribute", n), value_tokens(attrs[[n]])))
  })
  return(c(paste(typeof(x), length(x)), tokens, unlist(labels)))
}

# The token of the string `x`. A missing string is not the string "NA".
text_token <- function(x) {
  return(if (is.na(x)) "missing" else byte_token("string", x))
}

# TRUE for each file of `files` that is in `output` and whose rows of the record
# `record` of read_drawn() have the items and the digests of `wanted`, the value
# of drawn_items(), in order.
are_drawn <- function(files, wanted, record, output) {
  rows <- function(x, f) {
    return(paste(x$item, x$digest)[x$name == f])
  }
  return(vapply(
    files,
    function(f) {
      return(
        file.exists(file.path(output, f)) &&
          identical(rows(wanted, f), rows(record, f))
      )
    },
    logical(1),
    USE.NAMES = FALSE
  ))
}

# The name of the record of render_built() in the folder of the sources.
rendered_file <- "rendered.tsv"

# What a draft of the project `home` shows now: `numbers`, the value of
# numbers_digest() for `blocks_values`; `code`, the digest of the functions and the constants of
# `blocks_file` and of the project formatters, of the format of each block and of
# its figure, and of the name of its table; `values`, the path `blocks_values`; and `fake`,
# "TRUE" or "FALSE", that element of the stamp of `blocks_values`. `numbers` and `code` do not
# change with the number of a figure. `code` changes with the name of a table, because
# word_table() finds the block of a table by this name. The paths are relative to `home`.
rendered_record <- function(
  home,
  blocks_file,
  blocks_values,
  formatters_file
) {
  for (arg in list(blocks_file, blocks_values)) {
    if (!is_nonempty_string(arg)) {
      stop(
        "`blocks_file` and `blocks_values` must each be one string, a file.",
        call. = FALSE
      )
    }
  }
  # read_rendered() reads no other path back.
  if (is.na(valid_or_na(blocks_values, rendered_forms[["values"]]))) {
    stop(
      "`blocks_values` must be the path of a blocks file relative to `home`, ",
      "which ends with .qs2.",
      call. = FALSE
    )
  }
  values <- file.path(home, blocks_values)
  if (!utils::file_test("-f", values)) {
    stop(
      "There is no ",
      values,
      ". Write it with writeit::make_blocks().",
      call. = FALSE
    )
  }
  read <- qs2::qs_read(values)
  stamp <- attr(read, stamp_attribute, exact = TRUE)
  fault <- stamp_fault(stamp)
  if (!is.null(fault)) {
    stop(
      values,
      ": ",
      fault,
      ". Write it again with writeit::make_blocks().",
      call. = FALSE
    )
  }
  shape <- checked_shape(file.path(home, blocks_file))
  elements <- shape$elements
  formatters <- formatters_path(formatters_file, blocks_file, home)
  tables <- declared_tables(elements)
  shown <- lapply(names(elements), function(k) {
    args <- elements[[k]]$args
    return(c(
      byte_token("block", k),
      if (k %in% names(tables)) byte_token("table", tables[[k]]),
      code_tokens(args[["format"]]),
      code_tokens(unnumbered_figure(args[["figure"]]))
    ))
  })
  code <- c(
    all_tokens(shape$tokens),
    "formatters",
    all_tokens(formatters_code(formatters)$tokens),
    all_tokens(shown)
  )
  return(c(
    numbers = numbers_digest(read),
    code = tokens_md5(code),
    values = blocks_values,
    fake = as.character(stamp[["fake"]])
  ))
}

# The digest of the block values `values` with their stamp: each value with its name,
# and the elements of the stamp that a new run with the same values and code does not
# change. results_md5 and manifest_extra are left out, because the results file and its
# manifest hold the date of the run.
numbers_digest <- function(values) {
  stamp <- attr(values, stamp_attribute, exact = TRUE)
  each <- lapply(names(values), function(k) {
    return(c(byte_token("block", k), value_tokens(values[[k]])))
  })
  fixed <- c("code_md5", "run_all", "version", "scenario", "sim", "fake")
  return(tokens_md5(c(
    unlist(lapply(fixed, function(k) {
      return(c(byte_token("stamp", k), value_tokens(stamp[[k]])))
    })),
    source_tokens(stamp[["source_md5"]]),
    all_tokens(each)
  )))
}

#' Read the record of a rendered draft
#'
#' `read_rendered()` reads `resources/rendered.tsv`, which [render_built()] writes into
#' the folder of a draft. It tells which blocks file the draft shows.
#'
#' @param built The folder of the draft, for example `"manuscript/built/v001_m01"`.
#' @details
#' `read_rendered()` checks the form of each field, and compares the record with no
#' file. The rule `draft_current` of [check_all()] does. A field that is absent, cut
#' off, empty or of another form is `NA`. The rules `draft_current` and
#' `real_values_used` fail a draft with such a field.
#' @return `NULL` for a draft without a record. Otherwise a list with these 5 elements:
#'   - `numbers`: the digest of the block values, of the value code and of
#'     `source_md5`, 32 lower-case hex digits. A new run of the analysis with the same
#'     values and the same code does not change it.
#'   - `code`: the digest of the code of the blocks and of the formatters, 32
#'     lower-case hex digits.
#'   - `values`: the argument `blocks_values` of [render_built()], the path of the
#'     blocks file relative to the project folder. It ends with `.qs2`. An absolute
#'     path is `NA`.
#'   - `fake`: `"TRUE"` when the values of that file are fake, and `"FALSE"` otherwise.
#'   - `files`: the md5 of each file of the draft, 32 lower-case hex digits, named by
#'     the file.
#' @examples
#' built <- tempfile()
#' dir.create(file.path(built, "resources"), recursive = TRUE)
#' writeLines(
#'   c("name\tmd5", "values\tresults/v001/real/blocks.qs2", "fake\tFALSE"),
#'   file.path(built, "resources", "rendered.tsv")
#' )
#' read_rendered(built)$values
#' unlink(built, recursive = TRUE)
#' @family drafts
#' @export
read_rendered <- function(built) {
  record <- file.path(built, built_resources, rendered_file)
  if (!utils::file_test("-f", record)) {
    return(NULL)
  }
  lines <- readLines(record, warn = FALSE, encoding = "UTF-8")[-1]
  name <- sub("\t.*$", "", lines)
  # A line without a tab has no value.
  value <- ifelse(grepl("\t", lines), sub("^[^\t]*\t", "", lines), NA)
  # The elements are the first lines. A file of the output folder can have the same
  # name.
  own <- match(names(rendered_forms), utils::head(name, length(rendered_forms)))
  found <- lapply(seq_along(own), function(i) {
    return(valid_or_na(value[own[i]], rendered_forms[[i]]))
  })
  names(found) <- names(rendered_forms)
  other <- !seq_along(lines) %in% own
  files <- valid_or_na(value[other], md5_form)
  names(files) <- name[other]
  return(c(found, list(files = files)))
}

# The form of an md5, and of each element of rendered_record(), in order, as a regular
# expression of Perl. A path is relative: it does not start with /, \, ~ or the
# letter of a drive. It does not start with white space, and has no tab.
md5_form <- "^[0-9a-f]{32}$"
rendered_forms <- c(
  numbers = md5_form,
  code = md5_form,
  values = "^(?![/\\\\~\\s]|[A-Za-z]:)([^\t]*[^/\\\\\t])\\.qs2$",
  fake = "^(TRUE|FALSE)$"
)

# The values `x` as a character vector, with NA for each that does not match `form`.
valid_or_na <- function(x, form) {
  x[!grepl(form, x, perl = TRUE)] <- NA
  return(as.character(x))
}

# The names of the fields of `record`, a value of read_rendered(), that are NA.
damaged_fields <- function(record) {
  own <- record[names(rendered_forms)]
  bad <- names(own)[vapply(own, is.na, logical(1))]
  return(c(bad, names(record$files)[is.na(record$files)]))
}

# The code `x` of a figure without its name and its formats, or NULL. An external()
# gives NULL: the draft has a copy of its files, and built_outputs_current compares
# them.
unnumbered_figure <- function(x) {
  if (is.null(x) || is_external(x)) {
    return(NULL)
  }
  x <- match.call(figure, x)
  return(x[!names(x) %in% c("name", "formats")])
}

# The rule draft_current: the newest draft is not older than the numbers and the code
# of the blocks.
# - Its record rendered.tsv holds the values of rendered_record() as they are now. A
#   draft without the record fails.
# - Each file of that record is as the render left it, and the render wrote each
#   .docx at the top of the draft, see changed_draft_rows().
#
# One FAIL row for each fault. One SKIP row when there is no draft.
rule_draft_current <- function(
  path,
  files,
  blocks_file = "manuscript/blocks.R",
  blocks_values = "results/{version}/blocks.qs2",
  formatters_file = "manuscript/formatters.R",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$"
) {
  draft <- newest_draft(path, drafts, draft_pattern)
  if (is.null(draft)) {
    return(current_row("", "there is no draft", "SKIP"))
  }
  at <- list(
    blocks = fill_template(blocks_file, draft$analysis),
    values = fill_template(blocks_values, draft$analysis),
    formatters = fill_template(formatters_file, draft$analysis)
  )
  if (is.null(file_or_null(file.path(path, at$formatters)))) {
    at$formatters <- NULL
  }
  check <- function(rows) {
    return(rows_or_error("draft_current", path, draft$folder, rows))
  }
  return(rbind(
    check(old_draft_rows(path, draft$folder, at)),
    check(outside_code_rows(path, draft$folder))
  ))
}

# The rows of draft_current with the status `status`.
current_row <- function(path, detail, status = "FAIL") {
  return(handover_row("draft_current", status, path, detail))
}

# The rows `rows` of the rule `rule`, or one FAIL row on `file` with the error
# that R gives when it makes them, with each path relative to `path`.
rows_or_error <- function(rule, path, file, rows) {
  return(tryCatch(rows, error = function(e) {
    text <- relative_to(conditionMessage(e), path)
    detail <- paste0(file, ": ", sub("\\.$", "", text))
    return(handover_row(rule, "FAIL", file, detail))
  }))
}

# The rows of draft_current on the draft folder `draft`. `at` holds the paths
# of the blocks file, the values and the formatters.
old_draft_rows <- function(path, draft, at) {
  record <- file.path(draft, built_resources, rendered_file)
  had <- read_rendered(file.path(path, draft))
  if (is.null(had)) {
    return(current_row(
      draft,
      paste0(
        draft,
        ": there is no record ",
        record,
        " of writeit::render_built(), so nothing shows which numbers the ",
        "draft has"
      )
    ))
  }
  damaged <- intersect(damaged_fields(had), names(rendered_forms))
  if (length(damaged) > 0) {
    return(current_row(
      draft,
      paste0(
        draft,
        ": the record ",
        record,
        " has no valid ",
        damaged[1],
        ", so an older writeit::render_built() wrote it or the file is damaged"
      )
    ))
  }
  now <- rendered_record(path, at$blocks, at$values, at$formatters)
  than <- c(
    numbers = paste0("the values of ", at$values, " or their analysis files"),
    code = "the code of blocks.R or formatters.R"
  )
  now <- now[names(than)]
  old <- names(now)[now != unlist(had[names(now)])]
  return(rbind(
    current_row(
      rep(draft, length(old)),
      paste0(draft, ": the draft is older than ", than[old], recycle0 = TRUE)
    ),
    changed_draft_rows(path, draft, had$files)
  ))
}

# The rows of draft_current on the files of the draft folder `draft`. `had` holds
# the element files of read_rendered(). Each file of the record MUST be as the render left it,
# and each .docx at the top MUST be in the record. record_checklists() adds the
# checklists.
changed_draft_rows <- function(path, draft, had) {
  names <- names(had)
  built <- file.path(path, draft)
  changed <- changed_files(built, names, had)
  top <- top_files(built)
  docx <- top[grepl("\\.docx$", top, ignore.case = TRUE)]
  other <- setdiff(docx, names)
  file <- paste0(draft, "/", c(changed, other), recycle0 = TRUE)
  problem <- c(
    rep("it changed or went after the render", length(changed)),
    rep("the last build did not write it. Delete it", length(other))
  )
  return(current_row(file, paste0(file, ": ", problem, recycle0 = TRUE)))
}

# The files of `names` in the draft folder `built` that are absent, or whose digest
# is not that of `digests`. An absent file counts whatever `digests` holds, so NA
# never equals NA.
changed_files <- function(built, names, digests) {
  now <- draft_digests(built, names)
  return(names[is.na(now) | is.na(digests) | now != digests])
}

# Adds the files `files` of make_checklists() in the draft folder `built` to the
# record of render_built(). A draft without a record gets none, because then no
# render tells what the draft shows.
record_checklists <- function(built, files) {
  record <- file.path(built, built_resources, rendered_file)
  if (!file.exists(record)) {
    return(invisible(NULL))
  }
  had <- readLines(record, warn = FALSE)
  had <- had[!sub("\t.*$", "", had) %in% files]
  now <- draft_digests(built, files)
  writeLines(c(had, paste(files, now, sep = "\t", recycle0 = TRUE)), record)
  return(invisible(NULL))
}

# The digests of the files `files` of the draft folder `built`, named by file. An
# absent file has NA.
draft_digests <- function(built, files) {
  return(vapply(
    files,
    function(f) return(file_digest(file.path(built, f))),
    character(1)
  ))
}

# The extensions of the text sources whose line ends git can change.
text_source_pattern <- "\\.(qmd|R|md|bib|csl|ya?ml|tsv|csv|txt|lua)$"

# The md5 of the file `file`, or NA when it is absent. In a file with an extension
# of text_source_pattern, the line end CR LF counts as LF. Each other file has the
# md5 of its bytes, because a carriage return can be a part of its data.
file_digest <- function(file) {
  if (!utils::file_test("-f", file)) {
    return(NA_character_)
  }
  if (!grepl(text_source_pattern, file, ignore.case = TRUE)) {
    return(unname(tools::md5sum(file)))
  }
  bytes <- readBin(file, "raw", file.size(file))
  before_lf <- c(bytes[-1] == as.raw(10), FALSE)[seq_along(bytes)]
  return(raw_md5(bytes[!(bytes == as.raw(13) & before_lf)]))
}
