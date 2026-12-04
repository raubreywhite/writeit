# The checklists of a project: the files <guidelines>/*.yml. Each file is one
# reporting guideline in the checklist schema. The rule guidelines_valid
# checks each file, and read_guidelines() gives the items of all of them.
#
# All list access uses [[ ]], never $. `$` matches a part of a name, so
# y$design gives y$designs when the file has no key design.

# The top-level keys of a checklist file, and the keys of one entry of items.
guideline_keys <- c(
  "id",
  "title",
  "version",
  "source",
  "citation",
  "designs",
  "design",
  "items"
)
guideline_item_keys <- c("item", "section", "topic", "kind", "designs", "text")

# The key of an entry of a project copy: the reason why the item does not
# apply to the project. The base schema does not have it.
guideline_na_key <- "not_applicable"

# The key of a prose or an author entry of a project copy: the location in
# the manuscript that the authors give. The base schema does not have it.
guideline_reported_key <- "reported_in"

# The keys that an entry MAY have beyond the base schema, when the argument
# `keys` names them. Each key MUST be one string.
guideline_extra_item_keys <- c(guideline_na_key, guideline_reported_key)

# Stops unless `guidelines` is one folder name and `keys` holds distinct
# elements of guideline_extra_item_keys.
check_guideline_args <- function(guidelines, keys) {
  if (!is_nonempty_string(guidelines)) {
    stop(
      "`guidelines` must be one string, the folder of the checklist files.",
      call. = FALSE
    )
  }
  if (
    !is.character(keys) ||
      anyNA(keys) ||
      anyDuplicated(keys) > 0 ||
      !all(keys %in% guideline_extra_item_keys)
  ) {
    stop(
      "`keys` must be a character vector of distinct keys out of ",
      "\"not_applicable\" and \"reported_in\".",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The top-level keys that MAY be missing. A key of these that is there MUST
# have a value.
guideline_optional_keys <- c(
  "version",
  "source",
  "citation",
  "designs",
  "design"
)

# The values of the key kind of an entry.
guideline_kinds <- c("result", "prose", "author")

# The columns of read_guidelines(), in their order.
guideline_columns <- c(
  "id",
  "item",
  "section",
  "topic",
  "kind",
  "text",
  "designs",
  "file",
  "file_md5"
)

# The checklist files of the project in `home`: each file <x>.yml on the
# disk in the folder `guidelines`, as paths "<guidelines>/<x>.yml" relative
# to `home`, in radix order. A file in a folder under `guidelines` and a
# file with another extension, such as .yaml, are not checklist files.
guideline_files <- function(home, guidelines = "guidelines") {
  names <- list.files(
    file.path(home, guidelines),
    pattern = "\\.yml$",
    all.files = TRUE,
    no.. = TRUE
  )
  files <- paste0(guidelines, "/", names, recycle0 = TRUE)
  files <- files[!dir.exists(file.path(home, files))]
  return(sort(files, method = "radix"))
}

# TRUE when `x` is one string that is not NA and not empty.
is_nonempty_string <- function(x) {
  return(is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x))
}

# TRUE when `x` is a YAML sequence of strings with at least one element.
# read_guideline_file() keeps each sequence as an unnamed list, so a scalar
# string, such as designs: cohort, is a character vector and fails, and a
# map is a named list and fails.
is_string_list <- function(x) {
  return(
    is.list(x) &&
      is.null(names(x)) &&
      length(x) > 0 &&
      all(vapply(x, is_nonempty_string, logical(1)))
  )
}

# Reads and checks the checklist file `file` of the project in `home`.
# Returns a list:
# - problems: a character vector, one element per way that the file breaks
#   the schema. Empty for a valid file.
# - items: NULL when there is a problem, else the data.frame of the entries
#   that the key design keeps, with the columns of read_guidelines().
# - id: the key id when it is one string, else NA.
# An entry MAY have each key of `keys`, a subset of
# guideline_extra_item_keys, and items has a column for each, NA for an entry
# without it.
read_guideline_file <- function(home, file, keys = character(0)) {
  full <- file.path(home, file)
  y <- tryCatch(
    yaml::yaml.load(
      paste(readLines(full, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
      eval.expr = FALSE,
      handlers = list(seq = function(x) return(x))
    ),
    error = function(e) return(e)
  )
  if (inherits(y, "error")) {
    msg <- gsub("\\s+", " ", conditionMessage(y))
    return(list(
      problems = paste0("it is not valid YAML: ", trimws(msg)),
      items = NULL,
      id = NA_character_
    ))
  }
  if (!is.list(y) || is.null(names(y))) {
    return(list(
      problems = "it is not a YAML map with the keys id, title and items",
      items = NULL,
      id = NA_character_
    ))
  }
  problems <- guideline_top_problems(y)
  entries <- guideline_entries(y, keys)
  problems <- c(problems, entries$problems)
  id <- if (is_nonempty_string(y[["id"]])) y[["id"]] else NA_character_
  if (length(problems) > 0) {
    return(list(problems = problems, items = NULL, id = id))
  }
  items <- entries$items
  items$id <- rep(id, nrow(items))
  items$file <- rep(file, nrow(items))
  items$file_md5 <- rep(unname(tools::md5sum(full)), nrow(items))
  return(list(
    problems = character(0),
    items = items[, guideline_columns_of(keys)],
    id = id
  ))
}

# The problems of the top-level keys of the parsed checklist file `y`.
guideline_top_problems <- function(y) {
  return(c(
    guideline_key_problems(y),
    guideline_optional_problems(y),
    guideline_design_problems(y),
    guideline_items_problems(y)
  ))
}

# The problems of the keys of the parsed checklist file `y`: a key outside
# the schema, a missing id or title, and an id with another character than
# a-z, 0-9 and -.
guideline_key_problems <- function(y) {
  out <- character(0)
  unknown <- setdiff(names(y), guideline_keys)
  if (length(unknown) > 0) {
    out <- c(out, paste0("the key ", unknown, " is not a key of the schema"))
  }
  for (key in c("id", "title")) {
    if (!is_nonempty_string(y[[key]])) {
      out <- c(out, paste0("the key ", key, " is missing or not one string"))
    }
  }
  if (is_nonempty_string(y[["id"]]) && !grepl("^[a-z0-9-]+$", y[["id"]])) {
    out <- c(
      out,
      paste0("the id ", y[["id"]], " has a character other than a-z, 0-9 and -")
    )
  }
  return(out)
}

# The problems of the optional keys of the parsed checklist file `y`: a key
# that is present but empty, and a version, source or citation that is not
# one string.
guideline_optional_problems <- function(y) {
  out <- character(0)
  # A key with no value, such as "version:" or "citation: ~", is NULL in
  # `y` but is in names(y). It fails, and is not treated as a missing key.
  empty <- names(y)[vapply(y, is.null, logical(1))]
  for (key in intersect(guideline_optional_keys, empty)) {
    out <- c(out, paste0("the key ", key, " is present but empty"))
  }
  for (key in c("version", "source", "citation")) {
    if (!is.null(y[[key]]) && !is_nonempty_string(y[[key]])) {
      out <- c(out, paste0("the key ", key, " is not one string"))
    }
  }
  return(out)
}

# The problems of the keys designs and design of the parsed checklist file
# `y`.
guideline_design_problems <- function(y) {
  out <- character(0)
  designs <- y[["designs"]]
  if (!is.null(designs) && !is_string_list(designs)) {
    out <- c(out, "the key designs is not a list of strings")
  }
  design <- y[["design"]]
  if (
    !is.null(design) &&
      !(is_nonempty_string(design) &&
        is_string_list(designs) &&
        design %in% unlist(designs))
  ) {
    out <- c(out, "the key design is not one of the key designs")
  }
  return(out)
}

# The problem of the key items of the parsed checklist file `y`, or nothing.
guideline_items_problems <- function(y) {
  items <- y[["items"]]
  if (!is.list(items) || length(items) == 0) {
    return("the key items is missing or empty")
  }
  if (!is.null(names(items))) {
    return("the key items is not a YAML sequence of entries")
  }
  return(character(0))
}

# The entries of the key items of the parsed checklist file `y` that the key
# design keeps, and the problems of all entries. An entry without the key
# designs belongs to each design of the file. The key design keeps the
# entries of that design. Returns list(problems, items). `keys` is that of
# read_guideline_file().
guideline_entries <- function(y, keys = character(0)) {
  entries <- y[["items"]]
  if (!is.list(entries) || !is.null(names(entries))) {
    return(list(problems = character(0), items = NULL))
  }
  all_designs <- if (is_string_list(y[["designs"]])) {
    unlist(y[["designs"]])
  } else {
    character(0)
  }
  design <- if (is_nonempty_string(y[["design"]])) y[["design"]] else NULL
  problems <- character(0)
  rows <- list()
  for (i in seq_along(entries)) {
    e <- entries[[i]]
    found <- guideline_entry_problems(e, all_designs, keys)
    problems <- c(
      problems,
      paste0(guideline_entry_label(e, i), ": ", found, recycle0 = TRUE)
    )
    if (length(found) == 0) {
      rows[[length(rows) + 1]] <- guideline_entry_row(
        e,
        all_designs,
        design,
        keys
      )
    }
  }
  items <- guideline_entry_rows(rows, keys)
  return(list(
    problems = c(problems, guideline_duplicates(items)),
    items = items
  ))
}

# The label of the entry `e`, number `i` of items, in a problem: "item
# <item>" when it has an item id, and else "entry <i>".
guideline_entry_label <- function(e, i) {
  if (is.list(e) && is_nonempty_string(e[["item"]])) {
    return(paste0("item ", e[["item"]]))
  }
  return(paste0("entry ", i))
}

# The row of items of the valid entry `e`, or NULL when the key design
# `design` of the file, NULL for none, leaves it out. `all_designs` holds
# the key designs of the file, and an entry without designs has them all.
# The row has a column for each key of `keys`.
guideline_entry_row <- function(e, all_designs, design, keys = character(0)) {
  d <- if (is.null(e[["designs"]])) all_designs else unlist(e[["designs"]])
  if (!is.null(design) && !design %in% d) {
    return(NULL)
  }
  row <- data.frame(
    item = e[["item"]],
    section = e[["section"]],
    topic = e[["topic"]],
    kind = e[["kind"]],
    text = e[["text"]],
    designs = if (is.null(design)) paste(d, collapse = ", ") else design
  )
  for (key in keys) {
    row[[key]] <- if (is.null(e[[key]])) NA_character_ else e[[key]]
  }
  return(row)
}

# The rows `rows` of guideline_entry_row() as one data.frame, with the
# columns of an empty one when there is no row. `keys` is that of
# read_guideline_file().
guideline_entry_rows <- function(rows, keys = character(0)) {
  if (length(rows) == 0) {
    return(empty_guidelines(keys)[, c(
      "item",
      "section",
      "topic",
      "kind",
      "text",
      "designs",
      keys
    )])
  }
  return(do.call(rbind, rows))
}

# The problems of the entry `e` of items. `all_designs` holds the key designs
# of the file. `keys` is that of read_guideline_file().
guideline_entry_problems <- function(e, all_designs, keys = character(0)) {
  if (!is.list(e) || is.null(names(e))) {
    return("it is not a YAML map")
  }
  return(c(
    guideline_entry_key_problems(e, keys),
    guideline_entry_design_problems(e, all_designs)
  ))
}

# The problems of the keys of the entry `e`, a YAML map: a key outside the
# keys of an item, a missing key, and an unknown kind. Each key of `keys` is
# a key of an item too, see guideline_extra_problems().
guideline_entry_key_problems <- function(e, keys = character(0)) {
  out <- character(0)
  unknown <- setdiff(names(e), c(guideline_item_keys, keys))
  if (length(unknown) > 0) {
    out <- c(out, paste0("the key ", unknown, " is not a key of an item"))
  }
  for (key in c("item", "section", "topic", "kind", "text")) {
    if (!is_nonempty_string(e[[key]])) {
      out <- c(out, paste0("the key ", key, " is missing or not one string"))
    }
  }
  if (is_nonempty_string(e[["kind"]]) && !e[["kind"]] %in% guideline_kinds) {
    out <- c(
      out,
      paste0("the kind ", e[["kind"]], " is not result, prose or author")
    )
  }
  return(c(out, guideline_extra_problems(e, keys)))
}

# The problems of the keys `keys` of the entry `e`, a YAML map: a key that
# is there and is not one string. The key reported_in fails on a result
# entry, whose location comes from its blocks, and on an entry with the key
# not_applicable too.
guideline_extra_problems <- function(e, keys) {
  there <- intersect(keys, names(e))
  bad <- there[!vapply(e[there], is_nonempty_string, logical(1))]
  out <- paste0("the key ", bad, " is not one string", recycle0 = TRUE)
  if (!guideline_reported_key %in% there) {
    return(out)
  }
  if (identical(e[["kind"]], "result")) {
    out <- c(
      out,
      "it has the key reported_in, and the location of a result item comes from its blocks"
    )
  }
  if (guideline_na_key %in% names(e)) {
    out <- c(out, "it has both the keys not_applicable and reported_in")
  }
  return(out)
}

# The problems of the key designs of the entry `e`, a YAML map.
# `all_designs` holds the key designs of the file.
guideline_entry_design_problems <- function(e, all_designs) {
  out <- character(0)
  if ("designs" %in% names(e) && is.null(e[["designs"]])) {
    out <- c(out, "the key designs is present but empty")
  }
  d <- e[["designs"]]
  if (!is.null(d)) {
    if (length(all_designs) == 0) {
      out <- c(out, "it has the key designs, and the file has none")
    } else if (!is_string_list(d)) {
      out <- c(out, "the key designs is not a list of strings")
    } else if (!all(unlist(d) %in% all_designs)) {
      out <- c(out, "the key designs holds a value that the file does not")
    }
  }
  return(out)
}

# The problems of the item ids in `items`: an item id that comes twice for
# one design. A file without designs has one design.
guideline_duplicates <- function(items) {
  if (nrow(items) == 0) {
    return(character(0))
  }
  designs <- strsplit(items$designs, ", ", fixed = TRUE)
  designs[lengths(designs) == 0] <- ""
  item <- rep(items$item, lengths(designs))
  design <- unlist(designs)
  twice <- duplicated(paste(item, design, sep = "\r"))
  item <- item[twice]
  design <- design[twice]
  keep <- !duplicated(paste(item, design, sep = "\r"))
  return(paste0(
    "item ",
    item[keep],
    ": the item id comes more than once",
    ifelse(nzchar(design[keep]), paste0(" for the design ", design[keep]), ""),
    recycle0 = TRUE
  ))
}

# The columns of read_guidelines(), and a column for each key of `keys`.
guideline_columns_of <- function(keys = character(0)) {
  return(c(guideline_columns, keys))
}

# A data.frame with the columns of read_guidelines() and no row. `keys` is
# that of read_guideline_file().
empty_guidelines <- function(keys = character(0)) {
  columns <- guideline_columns_of(keys)
  out <- as.data.frame(
    stats::setNames(rep(list(character(0)), length(columns)), columns)
  )
  return(out)
}

# Reads each checklist file <guidelines>/<x>.yml of the project in `home`,
# and checks it. Returns a list with one element per file, named by the
# file, as read_guideline_file() gives it. A second file with the id of a
# file before it, in sorted order, gets a problem. `keys` is that of
# read_guideline_file().
check_guidelines <- function(home, guidelines, keys = character(0)) {
  files <- guideline_files(home, guidelines)
  out <- stats::setNames(
    lapply(files, read_guideline_file, home = home, keys = keys),
    files
  )
  ids <- vapply(out, function(x) return(x[["id"]]), character(1))
  for (i in seq_along(out)) {
    first <- match(ids[i], ids)
    if (!is.na(ids[i]) && first < i) {
      out[[i]][["problems"]] <- c(
        out[[i]][["problems"]],
        paste0("the id ", ids[i], " is also the id of ", files[first])
      )
      out[[i]][["items"]] <- NULL
    }
  }
  return(out)
}

#' Read the checklist files of a project
#'
#' `read_guidelines()` reads each checklist file `<guidelines>/<x>.yml` of
#' the project in `home` and gives its items. It stops when a file breaks
#' the checklist schema.
#'
#' A checklist file is a YAML map with the keys `id`, `title` and `items`.
#' It MAY have the keys `version`, `source`, `citation`, `designs` and
#' `design`. `items` is a sequence of entries. Each entry has the keys `item`,
#' `section`, `topic`, `kind` (`result`, `prose` or `author`) and `text`,
#' and MAY have `designs`. The key `design` of the file keeps the entries of
#' that design.
#'
#' The files are the `.yml` files on the disk directly in the folder
#' `guidelines`, hidden files too, in radix order of their names. git does
#' not change the list.
#'
#' The error names each file that breaks the schema, with its first
#' problem. `read_guidelines()` also stops when `keys` holds a key twice,
#' `NA` or a key other than the two below.
#'
#' @param home The top folder of the project.
#' @param guidelines The folder of the checklist files, relative to `home`.
#' @param keys The keys that an entry MAY have beyond the base schema.
#'   `"not_applicable"` holds the reason why the item does not apply.
#'   `"reported_in"` holds the location in the manuscript of a prose or an
#'   author item. An entry with a key that `keys` does not name breaks the
#'   schema. `character(0)` allows no extra key.
#' @return A data.frame with one row for each entry that the key `design`
#'   keeps, in the order of the files and of their entries. Each column is
#'   character:
#'   - `id`: the key `id` of the file.
#'   - `item`, `section`, `topic`, `kind` and `text`: the keys of the entry.
#'   - `designs`: the designs of the entry, joined by `", "`. These are its
#'     key `designs`, or the key `designs` of the file for an entry without
#'     it. A file with the key `design` gives that design. A file without
#'     `designs` gives `""`.
#'   - `file`: the path of the file relative to `home`, such as
#'     `"guidelines/strobe.yml"`.
#'   - `file_md5`: the md5 of the bytes of the file.
#'   - one column for each element of `keys`, in that order: the value of
#'     that key of the entry, or `NA`.
#'
#'   With no checklist file, the data.frame has these columns and no row.
#' @examples
#' home <- tempfile()
#' dir.create(file.path(home, "guidelines"), recursive = TRUE)
#' writeLines(
#'   c(
#'     "id: guide",
#'     "title: A guide",
#'     "items:",
#'     "  - item: \"1a\"",
#'     "    section: Methods",
#'     "    topic: Setting",
#'     "    kind: prose",
#'     "    text: Describe the setting"
#'   ),
#'   file.path(home, "guidelines", "guide.yml")
#' )
#' read_guidelines(home)[, c("id", "item", "kind")]
#' @family guidelines
#' @export
read_guidelines <- function(
  home = ".",
  guidelines = "guidelines",
  keys = c("not_applicable", "reported_in")
) {
  check_guideline_args(guidelines, keys)
  checked <- check_guidelines(home, guidelines, keys)
  bad <- Filter(function(x) return(length(x[["problems"]]) > 0), checked)
  if (length(bad) > 0) {
    first <- vapply(bad, function(x) return(x[["problems"]][1]), character(1))
    stop(
      "These checklist files break the schema of ?read_guidelines:\n",
      paste0("- ", names(bad), ": ", first, collapse = "\n"),
      call. = FALSE
    )
  }
  items <- lapply(checked, function(x) return(x[["items"]]))
  out <- do.call(rbind, c(list(empty_guidelines(keys)), unname(items)))
  rownames(out) <- NULL
  return(out)
}
