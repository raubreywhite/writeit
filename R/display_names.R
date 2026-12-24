# The rule display_names: the names of a set, such as the groups of a comparison, stand in
# one order in each table. The config file gives the sets.

# The most columns that a table has before its values: two levels of groups, and the first
# column inside them.
name_columns <- 3L

# The rule display_names. `names` is a map from the name of a set to its names in order, as
# check_names_param() leaves it. The rule reads each sheet of tables.xlsx in the folders
# `output` of the newest label, of the newest blocks file and of the newest draft, as
# drawings_current does.
#
# One FAIL row for each group of rows and each header row that is out of order. One PASS row
# names the sets that are in no table. A PASS row without a set, and a SKIP row without a
# workbook.
rule_display_names <- function(
  path,
  files,
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  blocks_values = "results/{version}/blocks.qs2",
  output = "results/{version}/output",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$",
  names = character(0)
) {
  if (length(names) == 0) {
    return(names_row("PASS", "", "names has no set, so no order is checked"))
  }
  labels <- c(
    newest_label(path, versions, version_pattern),
    newest_blocks_label(path, versions, version_pattern, blocks_values),
    newest_draft(path, drafts, draft_pattern)$analysis
  )
  labels <- unique(labels[!is.na(labels)])
  folders <- unlist(lapply(labels, function(l) {
    return(relative_to(glob_in(path, fill_template(output, l)), path))
  }))
  books <- value_books(path, unique(folders))
  if (length(books) == 0) {
    return(names_row(
      "SKIP",
      "",
      "there is no tables.xlsx in an output folder, so there is no name to check"
    ))
  }
  found <- lapply(books, function(book) {
    return(book_names(path, book, names))
  })
  rows <- do.call(rbind, lapply(found, function(f) return(f$rows)))
  if (nrow(rows) > 0) {
    return(rows)
  }
  used <- unlist(lapply(found, function(f) return(f$used)))
  unused <- setdiff(names(names), used)
  return(names_row(
    "PASS",
    "",
    paste0(
      "the headers and the first column of each table have the names of each ",
      "set in order",
      if (length(unused) > 0) {
        paste0(". No table has a name of ", paste(unused, collapse = ", "))
      }
    )
  ))
}

# The rows of display_names with the status `status`.
names_row <- function(status, path, detail) {
  return(handover_row("display_names", status, path, detail))
}

# The files tables.xlsx of the folders `folders`, also with fake_prefix.
value_books <- function(path, folders) {
  books <- paste0(
    rep(folders, each = 2),
    "/",
    c(display_tables_file, paste0(fake_prefix, display_tables_file)),
    recycle0 = TRUE
  )
  return(books[file.exists(file.path(path, books))])
}

# The names of the sets `sets` in the workbook `book`: `rows`, the FAIL rows, and `used`,
# the sets with a name in it.
book_names <- function(path, book, sets) {
  sheets <- book_cells_of(file.path(path, book))
  if (is.null(sheets)) {
    detail <- paste0(book, ": R cannot read its sheets")
    return(list(rows = names_row("FAIL", book, detail), used = character(0)))
  }
  detail <- used <- character(0)
  for (sheet in names(sheets)) {
    for (set in names(sets)) {
      got <- sheet_names(sheets[[sheet]], sets[[set]])
      used <- c(used, if (got$used) set)
      detail <- c(
        detail,
        paste0(
          book,
          ": the sheet ",
          sheet,
          " has ",
          sprintf(got$wrong, set),
          recycle0 = TRUE
        )
      )
    }
  }
  path <- rep(book, length(detail))
  return(list(rows = names_row("FAIL", path, detail), used = unique(used)))
}

# The cells of each sheet of the .xlsx file `file`, a named list of character matrices, or
# NULL when R cannot read it. The first row of a sheet is its header.
book_cells_of <- function(file) {
  sheets <- xlsx_sheets(file)
  if (is.null(sheets)) {
    return(NULL)
  }
  out <- tryCatch(
    lapply(sheets, function(sheet) {
      # openxlsx warns on an empty sheet, and returns NULL.
      x <- suppressWarnings(openxlsx::read.xlsx(
        file,
        sheet,
        colNames = FALSE,
        skipEmptyRows = FALSE,
        skipEmptyCols = FALSE
      ))
      if (is.null(x)) {
        return(matrix(character(0), 0, 0))
      }
      return(matrix(unlist(lapply(x, as.character)), nrow = nrow(x)))
    }),
    error = function(e) return(NULL)
  )
  if (is.null(out)) {
    return(NULL)
  }
  return(stats::setNames(out, sheets))
}

# The names of the set `set` in the cells `x` of a sheet: `used`, TRUE when it has one, and
# `wrong`, a text for each place where they are out of order.
sheet_names <- function(x, set) {
  if (length(x) == 0) {
    return(list(used = FALSE, wrong = character(0)))
  }
  head <- set_places(x[1, ], set)
  wrong <- order_fault(head, set, function(at) return("the headers"))
  used <- any(!is.na(head$place))
  body <- x[-1, , drop = FALSE]
  for (col in seq_len(min(ncol(body), name_columns))) {
    found <- set_places(body[, col], set)
    used <- used || any(!is.na(found$place))
    above <- row_runs(body[, seq_len(col - 1L), drop = FALSE])
    where <- function(at) {
      # Row 1 of the sheet is the header.
      return(paste0(
        "in column ",
        col,
        ", rows ",
        min(at) + 1L,
        " to ",
        max(at) + 1L,
        ", the names"
      ))
    }
    for (rows in split(seq_len(nrow(body)), above)) {
      wrong <- c(
        wrong,
        order_fault(found[rows, ], set, function(at) {
          return(where(rows[at]))
        })
      )
    }
  }
  return(list(used = used, wrong = wrong))
}

# The number of the run of each row of the matrix `x`: rows next to each other with the
# same cells. A matrix without a column is one run.
row_runs <- function(x) {
  n <- nrow(x)
  if (n < 2) {
    return(rep(1L, n))
  }
  key <- apply(x, 1, function(cells) {
    return(paste(encodeString(cells, quote = "\""), collapse = " "))
  })
  if (ncol(x) == 0) {
    key <- rep("", n)
  }
  return(cumsum(c(TRUE, key[-1] != key[-n])))
}

# What each cell of `cells` has of the set `set`, a data.frame: `place`, the place of its name
# in the set, or NA; and `measure`, the text after the name without numbers and signs, such
# as "n" of "Exposed: n" and "" of "Exposed (n = 120)". A cell has a name when its visible text
# is the name, or the name and then a bracket, a colon, a comma, a semicolon or "n =". The
# longest name wins.
set_places <- function(cells, set) {
  cells[is.na(cells)] <- ""
  # A footnote mark such as ^a^ is no part of the name.
  cells <- gsub("(?<!\\\\)\\^[^\\s^]+\\^", "", cells, perl = TRUE)
  text <- squeeze_space(vapply(
    cells,
    cell_plain,
    character(1),
    USE.NAMES = FALSE
  ))
  place <- rep(NA_integer_, length(text))
  measure <- rep("", length(text))
  for (i in order(nchar(set))) {
    name <- squeeze_space(set[i])
    rest <- substring(text, nchar(name) + 1L)
    more <- grepl("^( ?[(\\[:,;]| [nN] ?=)", rest, perl = TRUE)
    hit <- startsWith(text, name) & (!nzchar(rest) | more)
    place[hit] <- i
    measure[hit] <- rest[hit]
  }
  # The size of a group, such as "n = 120 (35%)", is no measure.
  size <- "\\b[nN] ?= ?[0-9][0-9.,\u00a0 ]*(?:[(,;] ?[0-9.,]+ ?%)?"
  measure <- gsub(size, "", measure, perl = TRUE)
  measure <- gsub("[^\\p{L}\\p{N}%]+", " ", measure, perl = TRUE)
  return(data.frame(place = place, measure = trimws(measure)))
}

# A text for each group of names that is not in the order of the set `set`. `found` is a value
# of set_places(), and `where` a function that gives the words for its elements `at`. Each text
# is a format of sprintf() with a place for the name of the set.
#
# A name with the same measure starts the next group. So Unexposed, Exposed, Unexposed, Exposed
# is two groups in order. "Unexposed: n", "Exposed: n", "Unexposed: %", "Exposed: %" is one
# group that is out of order, because the measures of one name stand next to each other.
order_fault <- function(found, set, where) {
  at <- which(!is.na(found$place))
  place <- found$place[at]
  group <- repeat_groups(paste(place, found$measure[at]))
  text <- function(i) return(gsub("%", "%%", names_text(set[i]), fixed = TRUE))
  out <- character(0)
  for (g in split(seq_along(place), group)) {
    names <- place[g][c(TRUE, diff(place[g]) != 0)]
    if (is.unsorted(names)) {
      out <- c(
        out,
        paste0(
          where(at[g]),
          " ",
          text(names),
          " of the set %s. They MUST come in the order ",
          text(sort(unique(names))),
          if (anyDuplicated(names) > 0) {
            ", with the columns or rows of one name next to each other"
          }
        )
      )
    }
  }
  return(out)
}

# The group of each element of `x`: an element that its group has already starts the next
# group. So 1, 2, 1, 2 is two groups in order, and 1, 2, 2, 1 has the group 2, 1.
repeat_groups <- function(x) {
  group <- integer(length(x))
  start <- 1L
  g <- 1L
  for (i in seq_along(x)) {
    if (x[i] %in% x[seq_len(i - start) + start - 1L]) {
      start <- i
      g <- g + 1L
    }
    group[i] <- g
  }
  return(group)
}

# The check_params of display_names: stops on a wrong map `names`, with the place in the
# config file `config`, and gives each set as a character vector.
check_names_param <- function(entry, rule, config) {
  sets <- entry[["names"]]
  where <- paste0(config, ": rules: ", rule, ": names")
  check_section_map(sets, where, "the names of the sets")
  if (anyDuplicated(names(sets)) > 0) {
    stop(where, " MUST have each set once.", call. = FALSE)
  }
  for (set in names(sets)) {
    # A word such as Yes is a boolean of YAML with its own text.
    x <- lapply(sets[[set]], function(v) {
      return(if (inherits(v, "checkit_yaml_bool")) as.vector(v) else v)
    })
    text <- vapply(x, is_nonempty_string, logical(1))
    if (is.list(sets[[set]]) && !is.null(names(sets[[set]]))) {
      text <- FALSE
    }
    if (length(x) < 2 || !all(text) || anyDuplicated(unlist(x)) > 0) {
      stop(
        where,
        ": ",
        set,
        " MUST be a list of two or more names in their order, each once. Put a ",
        "number in quotes.",
        call. = FALSE
      )
    }
    entry[["names"]][[set]] <- unlist(x)
  }
  return(entry)
}
