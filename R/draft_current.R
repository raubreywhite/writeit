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
# A digest covers the value, the declaration, each function and constant of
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
        digest <- rep(tokens_md5(tokens), length(x$formats) + 1)
        digest[which(x$formats == "pdf")] <- tokens_md5(c(
          tokens,
          pdf_device_name
        ))
        data.frame(
          name = file_of(c(
            paste0(x$name, ".", x$formats),
            display_figure_data_file
          )),
          item = x$name,
          digest = digest
        )
      } else {
        data.frame(
          name = file_of(display_tables_file),
          item = x$name,
          digest = tokens_md5(c(shared, e$format, code_tokens(code), value))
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

# What a draft of the project `home` shows now: `blocks`, the md5 of
# `blocks_values`; `code`, the digest of the functions and the constants of
# `blocks_file` and of the project formatters, of the format of each block and of
# its figure; `values`, the path `blocks_values`; and `fake`, "TRUE" or "FALSE", that
# element of the stamp of `blocks_values`. `blocks` and `code` do not change with the
# number of a figure or a table. The paths are relative to `home`.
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
  values <- file.path(home, blocks_values)
  if (!utils::file_test("-f", values)) {
    stop(
      "There is no ",
      values,
      ". Write it with writeit::make_blocks().",
      call. = FALSE
    )
  }
  md5 <- unname(tools::md5sum(values))
  stamp <- attr(qs2::qs_read(values), stamp_attribute, exact = TRUE)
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
  shown <- lapply(names(elements), function(k) {
    args <- elements[[k]]$args
    return(c(
      byte_token("block", k),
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
    blocks = md5,
    code = tokens_md5(code),
    values = blocks_values,
    fake = as.character(stamp[["fake"]])
  ))
}

# The record of render_built() of the draft folder `built`, as list(values, fake,
# files): the elements of rendered_record() with these names, and the lines of the
# files. NULL without a record. `values` and `fake` are NA in a record of an older
# writeit, which does not hold them.
read_rendered <- function(built) {
  record <- file.path(built, built_resources, rendered_file)
  if (!utils::file_test("-f", record)) {
    return(NULL)
  }
  lines <- readLines(record, warn = FALSE, encoding = "UTF-8")
  # The elements are the first lines. A file of the output folder can have the same
  # name.
  first <- lines[seq_len(min(length(lines), 1 + length(rendered_names)))][-1]
  name <- sub("\t.*$", "", first)
  value <- sub("^[^\t]*\t", "", first)
  own <- match(rendered_names, name)
  return(list(
    values = value[own[3]],
    fake = value[own[4]],
    lines = first,
    files = lines[-seq_len(1 + sum(!is.na(own)))]
  ))
}

# The names of the elements of rendered_record(), in order.
rendered_names <- c("blocks", "code", "values", "fake")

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
  return(rows_or_error(
    "draft_current",
    path,
    draft$folder,
    old_draft_rows(path, draft$folder, at)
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
  if (is.na(had$values) || !had$fake %in% c("TRUE", "FALSE")) {
    return(current_row(
      draft,
      paste0(
        draft,
        ": the record ",
        record,
        " does not name the values of the draft and whether they are fake, so ",
        "an older writeit::render_built() wrote it"
      )
    ))
  }
  now <- rendered_record(path, at$blocks, at$values, at$formatters)
  than <- c(
    blocks = paste0("the values of ", at$values),
    code = "the code of blocks.R or formatters.R"
  )
  now <- now[names(than)]
  old <- names(now)[!paste(names(now), now, sep = "\t") %in% had$lines]
  return(rbind(
    current_row(
      rep(draft, length(old)),
      paste0(draft, ": the draft is older than ", than[old], recycle0 = TRUE)
    ),
    changed_draft_rows(path, draft, had$files)
  ))
}

# The rows of draft_current on the files of the draft folder `draft`. `had` holds
# the lines of the record on the files. Each file of the record MUST be as the render left it,
# and each .docx at the top MUST be in the record. record_checklists() adds the
# checklists.
changed_draft_rows <- function(path, draft, had) {
  names <- sub("\t.*$", "", had)
  built <- file.path(path, draft)
  changed <- changed_files(built, names, sub("^.*\t", "", had))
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
