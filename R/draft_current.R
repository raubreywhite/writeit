# What a draft and its figures and tables show: the digests of drawn_items() in
# the record of draw_blocks(), the record of render_built(), and the rule
# draft_current, which compares both with the files as they are now.

# The digests of the figures and the tables of the blocks file `blocks_file`,
# for the values `values` with their stamp. A data.frame with one row for each
# figure file and for each sheet of a workbook, in radix order of the files and
# then in the order of the blocks: `name`, the file; `item`, the figure or the
# sheet; and `digest`. It parses `blocks_file` and `formatters_file` and runs no
# function of them.
#
# A digest covers the value, the declaration, each function and constant of
# `blocks_file` and `formatters_file`, and source_md5, run_all and fake of the
# stamp. It covers the value code too, because a drawing function MAY call it.
drawn_items <- function(values, blocks_file, formatters_file) {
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
  # is_declared() passed each call, so it runs only figure() or table_sheet().
  env <- list2env(lapply(shape$functions, eval, envir = baseenv()))
  rows <- list()
  for (k in names(shape$elements)) {
    e <- shape$elements[[k]]
    value <- value_tokens(values[[k]])
    code <- e$args[["figure"]]
    if (!is.null(code)) {
      f <- eval(code, env)
      rows[[length(rows) + 1]] <- data.frame(
        name = c(paste0(f$name, ".", f$formats), display_figure_data_file),
        item = f$name,
        digest = tokens_md5(c(shared, code_tokens(code), value))
      )
    }
    code <- e$args[["table"]]
    if (!is.null(code)) {
      rows[[length(rows) + 1]] <- data.frame(
        name = display_tables_file,
        item = eval(code, env)$name,
        digest = tokens_md5(c(shared, e$format, code_tokens(code), value))
      )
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
# `blocks_values`, and `code`, the digest of the functions and the constants of
# `blocks_file` and of the project formatters, of the format of each block and of
# its figure. Neither changes with the number of a figure or a table. The paths are
# relative to `home`.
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
    blocks = unname(tools::md5sum(values)),
    code = tokens_md5(code)
  ))
}

# The code `x` of a figure without its name and its formats, or NULL.
unnumbered_figure <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  x <- match.call(figure, x)
  return(x[!names(x) %in% c("name", "formats")])
}

# The rule draft_current: nothing that the paper shows is older than the numbers
# and the code of the blocks.
# - The record rendered.tsv of the newest draft holds the values of
#   rendered_record() as they are now. A draft without the record fails.
# - Each file of that record is as the render left it, and the render wrote each
#   .docx at the top of the draft, see changed_draft_rows().
# - The files of `output` are those of drawn_items() with the digests as they
#   are now, for newest_blocks_label() and for the version of the draft.
#
# One FAIL row for each draft fault and for each file. One SKIP row when there
# is no draft and no `blocks_values`.
rule_draft_current <- function(
  path,
  files,
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  blocks_file = "manuscript/blocks.R",
  blocks_values = "results/{version}/blocks.qs2",
  formatters_file = "manuscript/formatters.R",
  output = "results/{version}/output",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$"
) {
  label <- newest_blocks_label(path, versions, version_pattern, blocks_values)
  draft <- newest_draft(path, drafts, draft_pattern)
  labels <- unique(c(label[!is.na(label)], draft$analysis))
  if (length(labels) == 0) {
    return(current_row(
      "",
      paste0("there is no draft and no file ", blocks_values),
      "SKIP"
    ))
  }
  rows <- lapply(labels, function(l) {
    at <- list(
      blocks = fill_template(blocks_file, l),
      values = fill_template(blocks_values, l),
      formatters = fill_template(formatters_file, l),
      output = fill_template(output, l)
    )
    if (is.null(file_or_null(file.path(path, at$formatters)))) {
      at$formatters <- NULL
    }
    return(rbind(
      if (identical(l, draft$analysis)) {
        rows_or_error(
          path,
          draft$folder,
          old_draft_rows(path, draft$folder, at)
        )
      },
      if (utils::file_test("-f", file.path(path, at$values))) {
        rows_or_error(path, at$values, old_drawn_rows(path, at))
      }
    ))
  })
  return(do.call(rbind, rows))
}

# The rows of draft_current with the status `status`.
current_row <- function(path, detail, status = "FAIL") {
  return(handover_row("draft_current", status, path, detail))
}

# The rows `rows` of draft_current, or one FAIL row on `file` with the error
# that R gives when it makes them, with each path relative to `path`.
rows_or_error <- function(path, file, rows) {
  return(tryCatch(rows, error = function(e) {
    text <- relative_to(conditionMessage(e), path)
    return(current_row(file, paste0(file, ": ", sub("\\.$", "", text))))
  }))
}

# The rows of draft_current on the draft folder `draft`. `at` holds the paths
# of the blocks file, the values and the formatters.
old_draft_rows <- function(path, draft, at) {
  record <- file.path(draft, built_resources, rendered_file)
  if (!utils::file_test("-f", file.path(path, record))) {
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
  now <- rendered_record(path, at$blocks, at$values, at$formatters)
  had <- readLines(file.path(path, record), warn = FALSE)
  old <- names(now)[!paste(names(now), now, sep = "\t") %in% had]
  than <- c(
    blocks = paste0("the values of ", at$values),
    code = "the code of blocks.R or formatters.R"
  )
  return(rbind(
    current_row(
      rep(draft, length(old)),
      paste0(draft, ": the draft is older than ", than[old], recycle0 = TRUE)
    ),
    changed_draft_rows(path, draft, had[-1])
  ))
}

# The rows of draft_current on the files of the draft folder `draft`. `had` holds
# the lines of the record. Each file of the record MUST be as the render left it,
# and each .docx at the top MUST be in the record. record_checklists() adds the
# checklists.
changed_draft_rows <- function(path, draft, had) {
  names <- sub("\t.*$", "", had)
  keep <- !names %in% c("blocks", "code")
  names <- names[keep]
  built <- file.path(path, draft)
  changed <- changed_files(built, names, sub("^.*\t", "", had[keep]))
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

# The rows of draft_current on the files of draw_blocks() in the folder
# `at$output`.
old_drawn_rows <- function(path, at) {
  output <- file.path(path, at$output)
  wanted <- drawn_items(
    qs2::qs_read(file.path(path, at$values)),
    file.path(path, at$blocks),
    formatters_path(at$formatters, at$blocks, path)
  )
  record <- read_drawn(output)
  files <- sort(union(wanted$name, record$name), method = "radix")
  there <- file.exists(file.path(output, files))
  md5 <- unname(tools::md5sum(file.path(output, files)))
  problem <- rep(NA_character_, length(files))
  problem[!are_drawn(files, wanted, record, output)] <-
    "it is older than the values or the code of its blocks"
  problem[!paste(files, md5) %in% paste(record$name, record$md5)] <-
    "writeit::draw_blocks() did not write the file that is there"
  problem[!there] <- "there is no such file, and a block has it"
  problem[!files %in% wanted$name] <- "no block has it any more"
  bad <- !is.na(problem)
  file <- file.path(at$output, files[bad])
  return(current_row(file, paste0(file, ": ", problem[bad], recycle0 = TRUE)))
}
